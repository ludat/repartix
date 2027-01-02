module Generated.Api exposing(..)

import Json.Decode
import Json.Encode exposing (Value)
-- The following module comes from bartavelle/json-helpers
import Json.Helpers exposing (..)
import Dict exposing (Dict)
import Set
import Http
import String
import Url.Builder

import Utils.Posix exposing (Posix, jsonDecPosix, jsonEncPosix)
import Date
import Utils.Day exposing (Day, jsonDecDay, jsonEncDay)
type alias CreateGrupoParams  =
   { grupoName: String
   , grupoParticipante: String
   }

jsonDecCreateGrupoParams : Json.Decode.Decoder ( CreateGrupoParams )
jsonDecCreateGrupoParams =
   Json.Decode.succeed CreateGrupoParams
   |> required "grupoName" (Json.Decode.string)
   |> required "grupoParticipante" (Json.Decode.string)

jsonEncCreateGrupoParams : CreateGrupoParams -> Value
jsonEncCreateGrupoParams  val =
   Json.Encode.object
   [ ("grupoName", Json.Encode.string val.grupoName)
   , ("grupoParticipante", Json.Encode.string val.grupoParticipante)
   ]



type alias CreateGrupoAsUserParams  =
   { grupoName: String
   }

jsonDecCreateGrupoAsUserParams : Json.Decode.Decoder ( CreateGrupoAsUserParams )
jsonDecCreateGrupoAsUserParams =
   Json.Decode.succeed CreateGrupoAsUserParams |> custom (Json.Decode.string)

jsonEncCreateGrupoAsUserParams : CreateGrupoAsUserParams -> Value
jsonEncCreateGrupoAsUserParams  val =
   Json.Encode.string val.grupoName


type alias RequestCodeParams  =
   { email: Email
   }

jsonDecRequestCodeParams : Json.Decode.Decoder ( RequestCodeParams )
jsonDecRequestCodeParams =
   Json.Decode.succeed RequestCodeParams |> custom (jsonDecEmail)

jsonEncRequestCodeParams : RequestCodeParams -> Value
jsonEncRequestCodeParams  val =
   jsonEncEmail val.email


type alias LoginChallenge  =
   { challenge: String
   }

jsonDecLoginChallenge : Json.Decode.Decoder ( LoginChallenge )
jsonDecLoginChallenge =
   Json.Decode.succeed LoginChallenge |> custom (Json.Decode.string)

jsonEncLoginChallenge : LoginChallenge -> Value
jsonEncLoginChallenge  val =
   Json.Encode.string val.challenge


type alias VerifyParams  =
   { challenge: String
   , code: String
   }

jsonDecVerifyParams : Json.Decode.Decoder ( VerifyParams )
jsonDecVerifyParams =
   Json.Decode.succeed VerifyParams
   |> required "challenge" (Json.Decode.string)
   |> required "code" (Json.Decode.string)

jsonEncVerifyParams : VerifyParams -> Value
jsonEncVerifyParams  val =
   Json.Encode.object
   [ ("challenge", Json.Encode.string val.challenge)
   , ("code", Json.Encode.string val.code)
   ]



type VerifyResult  =
    VerifyLoggedIn User
    | VerifyNeedsRegistration String

jsonDecVerifyResult : Json.Decode.Decoder ( VerifyResult )
jsonDecVerifyResult =
    let jsonDecDictVerifyResult = Dict.fromList
            [ ("VerifyLoggedIn", Json.Decode.lazy (\_ -> Json.Decode.map VerifyLoggedIn (jsonDecUser)))
            , ("VerifyNeedsRegistration", Json.Decode.lazy (\_ -> Json.Decode.map VerifyNeedsRegistration (Json.Decode.string)))
            ]
    in  decodeSumObjectWithSingleField  "VerifyResult" jsonDecDictVerifyResult

jsonEncVerifyResult : VerifyResult -> Value
jsonEncVerifyResult  val =
    let keyval v = case v of
                    VerifyLoggedIn v1 -> ("VerifyLoggedIn", encodeValue (jsonEncUser v1))
                    VerifyNeedsRegistration v1 -> ("VerifyNeedsRegistration", encodeValue (Json.Encode.string v1))
    in encodeSumObjectWithSingleField keyval val



type alias RegisterParams  =
   { registrationToken: String
   , nombre: String
   }

jsonDecRegisterParams : Json.Decode.Decoder ( RegisterParams )
jsonDecRegisterParams =
   Json.Decode.succeed RegisterParams
   |> required "registrationToken" (Json.Decode.string)
   |> required "nombre" (Json.Decode.string)

jsonEncRegisterParams : RegisterParams -> Value
jsonEncRegisterParams  val =
   Json.Encode.object
   [ ("registrationToken", Json.Encode.string val.registrationToken)
   , ("nombre", Json.Encode.string val.nombre)
   ]



type alias UpdateMeParams  =
   { nombre: String
   , datosDeCobro: (Maybe String)
   }

jsonDecUpdateMeParams : Json.Decode.Decoder ( UpdateMeParams )
jsonDecUpdateMeParams =
   Json.Decode.succeed UpdateMeParams
   |> required "nombre" (Json.Decode.string)
   |> fnullable "datosDeCobro" (Json.Decode.string)

jsonEncUpdateMeParams : UpdateMeParams -> Value
jsonEncUpdateMeParams  val =
   Json.Encode.object
   [ ("nombre", Json.Encode.string val.nombre)
   , ("datosDeCobro", (maybeEncode (Json.Encode.string)) val.datosDeCobro)
   ]



type alias Email  = String

jsonDecEmail : Json.Decode.Decoder ( Email )
jsonDecEmail =
    Json.Decode.string

jsonEncEmail : Email -> Value
jsonEncEmail  val = Json.Encode.string val



type alias User  =
   { id: ULID
   , email: Email
   , nombre: String
   , datosDeCobro: (Maybe String)
   }

jsonDecUser : Json.Decode.Decoder ( User )
jsonDecUser =
   Json.Decode.succeed User
   |> required "id" (jsonDecULID)
   |> required "email" (jsonDecEmail)
   |> required "nombre" (Json.Decode.string)
   |> fnullable "datosDeCobro" (Json.Decode.string)

jsonEncUser : User -> Value
jsonEncUser  val =
   Json.Encode.object
   [ ("id", jsonEncULID val.id)
   , ("email", jsonEncEmail val.email)
   , ("nombre", Json.Encode.string val.nombre)
   , ("datosDeCobro", (maybeEncode (Json.Encode.string)) val.datosDeCobro)
   ]



type alias UpdateGrupoParams  =
   { nombre: String
   , monedaPorDefecto: Moneda
   }

jsonDecUpdateGrupoParams : Json.Decode.Decoder ( UpdateGrupoParams )
jsonDecUpdateGrupoParams =
   Json.Decode.succeed UpdateGrupoParams
   |> required "nombre" (Json.Decode.string)
   |> required "monedaPorDefecto" (jsonDecMoneda)

jsonEncUpdateGrupoParams : UpdateGrupoParams -> Value
jsonEncUpdateGrupoParams  val =
   Json.Encode.object
   [ ("nombre", Json.Encode.string val.nombre)
   , ("monedaPorDefecto", jsonEncMoneda val.monedaPorDefecto)
   ]



type alias ReceiptImageRequest  =
   { imageBase64: String
   }

jsonDecReceiptImageRequest : Json.Decode.Decoder ( ReceiptImageRequest )
jsonDecReceiptImageRequest =
   Json.Decode.succeed ReceiptImageRequest |> custom (Json.Decode.string)

jsonEncReceiptImageRequest : ReceiptImageRequest -> Value
jsonEncReceiptImageRequest  val =
   Json.Encode.string val.imageBase64


type ReceiptImageResponse  =
    ReceiptImageSuccess {items: (List RepartijaItem)}
    | ReceiptImageError {error: String}

jsonDecReceiptImageResponse : Json.Decode.Decoder ( ReceiptImageResponse )
jsonDecReceiptImageResponse =
    let jsonDecDictReceiptImageResponse = Dict.fromList
            [ ("ReceiptImageSuccess", Json.Decode.lazy (\_ -> Json.Decode.map ReceiptImageSuccess (   Json.Decode.succeed (\pitems -> { items = pitems })    |> required "items" (Json.Decode.list (jsonDecRepartijaItem)))))
            , ("ReceiptImageError", Json.Decode.lazy (\_ -> Json.Decode.map ReceiptImageError (   Json.Decode.succeed (\perror -> { error = perror })    |> required "error" (Json.Decode.string))))
            ]
    in  decodeSumObjectWithSingleField  "ReceiptImageResponse" jsonDecDictReceiptImageResponse

jsonEncReceiptImageResponse : ReceiptImageResponse -> Value
jsonEncReceiptImageResponse  val =
    let keyval v = case v of
                    ReceiptImageSuccess vs -> ("ReceiptImageSuccess", encodeObject [("items", (Json.Encode.list jsonEncRepartijaItem) vs.items)])
                    ReceiptImageError vs -> ("ReceiptImageError", encodeObject [("error", Json.Encode.string vs.error)])
    in encodeSumObjectWithSingleField keyval val



type alias ParticipanteAddParams  =
   { name: String
   }

jsonDecParticipanteAddParams : Json.Decode.Decoder ( ParticipanteAddParams )
jsonDecParticipanteAddParams =
   Json.Decode.succeed ParticipanteAddParams |> custom (Json.Decode.string)

jsonEncParticipanteAddParams : ParticipanteAddParams -> Value
jsonEncParticipanteAddParams  val =
   Json.Encode.string val.name


type alias ParticipanteUpdateParams  =
   { nombre: String
   , datosDeCobro: (Maybe String)
   }

jsonDecParticipanteUpdateParams : Json.Decode.Decoder ( ParticipanteUpdateParams )
jsonDecParticipanteUpdateParams =
   Json.Decode.succeed ParticipanteUpdateParams
   |> required "nombre" (Json.Decode.string)
   |> fnullable "datosDeCobro" (Json.Decode.string)

jsonEncParticipanteUpdateParams : ParticipanteUpdateParams -> Value
jsonEncParticipanteUpdateParams  val =
   Json.Encode.object
   [ ("nombre", Json.Encode.string val.nombre)
   , ("datosDeCobro", (maybeEncode (Json.Encode.string)) val.datosDeCobro)
   ]



type ParticipanteUsage  =
    UsedInGasto 
    | UsedInRepartija 
    | UsedInTransferencia 

jsonDecParticipanteUsage : Json.Decode.Decoder ( ParticipanteUsage )
jsonDecParticipanteUsage = 
    let jsonDecDictParticipanteUsage = Dict.fromList [("UsedInGasto", UsedInGasto), ("UsedInRepartija", UsedInRepartija), ("UsedInTransferencia", UsedInTransferencia)]
    in  decodeSumUnaries "ParticipanteUsage" jsonDecDictParticipanteUsage

jsonEncParticipanteUsage : ParticipanteUsage -> Value
jsonEncParticipanteUsage  val =
    case val of
        UsedInGasto -> Json.Encode.string "UsedInGasto"
        UsedInRepartija -> Json.Encode.string "UsedInRepartija"
        UsedInTransferencia -> Json.Encode.string "UsedInTransferencia"



type ParticipanteError  =
    ParticipanteNotFound 
    | EmptyName 
    | NameAlreadyTaken 
    | ParticipanteInUse ParticipanteUsage

jsonDecParticipanteError : Json.Decode.Decoder ( ParticipanteError )
jsonDecParticipanteError =
    let jsonDecDictParticipanteError = Dict.fromList
            [ ("ParticipanteNotFound", Json.Decode.lazy (\_ -> Json.Decode.succeed ParticipanteNotFound))
            , ("EmptyName", Json.Decode.lazy (\_ -> Json.Decode.succeed EmptyName))
            , ("NameAlreadyTaken", Json.Decode.lazy (\_ -> Json.Decode.succeed NameAlreadyTaken))
            , ("ParticipanteInUse", Json.Decode.lazy (\_ -> Json.Decode.map ParticipanteInUse (jsonDecParticipanteUsage)))
            ]
    in  decodeSumObjectWithSingleField  "ParticipanteError" jsonDecDictParticipanteError

jsonEncParticipanteError : ParticipanteError -> Value
jsonEncParticipanteError  val =
    let keyval v = case v of
                    ParticipanteNotFound  -> ("ParticipanteNotFound", encodeValue (Json.Encode.list identity []))
                    EmptyName  -> ("EmptyName", encodeValue (Json.Encode.list identity []))
                    NameAlreadyTaken  -> ("NameAlreadyTaken", encodeValue (Json.Encode.list identity []))
                    ParticipanteInUse v1 -> ("ParticipanteInUse", encodeValue (jsonEncParticipanteUsage v1))
    in encodeSumObjectWithSingleField keyval val



type ParticipanteClaimError  =
    ClaimedByOtherUser 
    | AlreadyOwnAnotherParticipante 
    | ParticipanteError ParticipanteError

jsonDecParticipanteClaimError : Json.Decode.Decoder ( ParticipanteClaimError )
jsonDecParticipanteClaimError =
    let jsonDecDictParticipanteClaimError = Dict.fromList
            [ ("ClaimedByOtherUser", Json.Decode.lazy (\_ -> Json.Decode.succeed ClaimedByOtherUser))
            , ("AlreadyOwnAnotherParticipante", Json.Decode.lazy (\_ -> Json.Decode.succeed AlreadyOwnAnotherParticipante))
            , ("ParticipanteError", Json.Decode.lazy (\_ -> Json.Decode.map ParticipanteError (jsonDecParticipanteError)))
            ]
    in  decodeSumObjectWithSingleField  "ParticipanteClaimError" jsonDecDictParticipanteClaimError

jsonEncParticipanteClaimError : ParticipanteClaimError -> Value
jsonEncParticipanteClaimError  val =
    let keyval v = case v of
                    ClaimedByOtherUser  -> ("ClaimedByOtherUser", encodeValue (Json.Encode.list identity []))
                    AlreadyOwnAnotherParticipante  -> ("AlreadyOwnAnotherParticipante", encodeValue (Json.Encode.list identity []))
                    ParticipanteError v1 -> ("ParticipanteError", encodeValue (jsonEncParticipanteError v1))
    in encodeSumObjectWithSingleField keyval val



type ClaimParticipanteResult  =
    ClaimAccepted Participante
    | ClaimRejected ParticipanteClaimError

jsonDecClaimParticipanteResult : Json.Decode.Decoder ( ClaimParticipanteResult )
jsonDecClaimParticipanteResult =
    let jsonDecDictClaimParticipanteResult = Dict.fromList
            [ ("ClaimAccepted", Json.Decode.lazy (\_ -> Json.Decode.map ClaimAccepted (jsonDecParticipante)))
            , ("ClaimRejected", Json.Decode.lazy (\_ -> Json.Decode.map ClaimRejected (jsonDecParticipanteClaimError)))
            ]
    in  decodeSumObjectWithSingleField  "ClaimParticipanteResult" jsonDecDictClaimParticipanteResult

jsonEncClaimParticipanteResult : ClaimParticipanteResult -> Value
jsonEncClaimParticipanteResult  val =
    let keyval v = case v of
                    ClaimAccepted v1 -> ("ClaimAccepted", encodeValue (jsonEncParticipante v1))
                    ClaimRejected v1 -> ("ClaimRejected", encodeValue (jsonEncParticipanteClaimError v1))
    in encodeSumObjectWithSingleField keyval val



type DeleteParticipanteResult  =
    DeleteAccepted ULID
    | DeleteRejected ParticipanteError

jsonDecDeleteParticipanteResult : Json.Decode.Decoder ( DeleteParticipanteResult )
jsonDecDeleteParticipanteResult =
    let jsonDecDictDeleteParticipanteResult = Dict.fromList
            [ ("DeleteAccepted", Json.Decode.lazy (\_ -> Json.Decode.map DeleteAccepted (jsonDecULID)))
            , ("DeleteRejected", Json.Decode.lazy (\_ -> Json.Decode.map DeleteRejected (jsonDecParticipanteError)))
            ]
    in  decodeSumObjectWithSingleField  "DeleteParticipanteResult" jsonDecDictDeleteParticipanteResult

jsonEncDeleteParticipanteResult : DeleteParticipanteResult -> Value
jsonEncDeleteParticipanteResult  val =
    let keyval v = case v of
                    DeleteAccepted v1 -> ("DeleteAccepted", encodeValue (jsonEncULID v1))
                    DeleteRejected v1 -> ("DeleteRejected", encodeValue (jsonEncParticipanteError v1))
    in encodeSumObjectWithSingleField keyval val



type ResumenGrupo  =
    ResumenDeGrupoAbierto ResumenAbierto
    | ResumenDeGrupoCongelado 

jsonDecResumenGrupo : Json.Decode.Decoder ( ResumenGrupo )
jsonDecResumenGrupo =
    let jsonDecDictResumenGrupo = Dict.fromList
            [ ("ResumenDeGrupoAbierto", Json.Decode.lazy (\_ -> Json.Decode.map ResumenDeGrupoAbierto (jsonDecResumenAbierto)))
            , ("ResumenDeGrupoCongelado", Json.Decode.lazy (\_ -> Json.Decode.succeed ResumenDeGrupoCongelado))
            ]
    in  decodeSumObjectWithSingleField  "ResumenGrupo" jsonDecDictResumenGrupo

jsonEncResumenGrupo : ResumenGrupo -> Value
jsonEncResumenGrupo  val =
    let keyval v = case v of
                    ResumenDeGrupoAbierto v1 -> ("ResumenDeGrupoAbierto", encodeValue (jsonEncResumenAbierto v1))
                    ResumenDeGrupoCongelado  -> ("ResumenDeGrupoCongelado", encodeValue (Json.Encode.list identity []))
    in encodeSumObjectWithSingleField keyval val



type alias ResumenAbierto  =
   { netos: (PorMoneda (Netos Monto))
   , consolidado: ConsolidadoNetos
   , cantidadPagos: Int
   , cantidadPagosInvalidos: Int
   }

jsonDecResumenAbierto : Json.Decode.Decoder ( ResumenAbierto )
jsonDecResumenAbierto =
   Json.Decode.succeed ResumenAbierto
   |> required "netos" (jsonDecPorMoneda (jsonDecNetos (jsonDecMonto)))
   |> required "consolidado" (jsonDecConsolidadoNetos)
   |> required "cantidadPagos" (Json.Decode.int)
   |> required "cantidadPagosInvalidos" (Json.Decode.int)

jsonEncResumenAbierto : ResumenAbierto -> Value
jsonEncResumenAbierto  val =
   Json.Encode.object
   [ ("netos", (jsonEncPorMoneda ((jsonEncNetos (jsonEncMonto)))) val.netos)
   , ("consolidado", jsonEncConsolidadoNetos val.consolidado)
   , ("cantidadPagos", Json.Encode.int val.cantidadPagos)
   , ("cantidadPagosInvalidos", Json.Encode.int val.cantidadPagosInvalidos)
   ]



type alias PorParticipante a = (List (ParticipanteId, a))

jsonDecPorParticipante : Json.Decode.Decoder a -> Json.Decode.Decoder ( PorParticipante a )
jsonDecPorParticipante localDecoder_a =
    Json.Decode.list (Json.Decode.map2 tuple2 (Json.Decode.index 0 (jsonDecParticipanteId)) (Json.Decode.index 1 (localDecoder_a)))

jsonEncPorParticipante : (a -> Value) -> PorParticipante a -> Value
jsonEncPorParticipante localEncoder_a val = (Json.Encode.list (\(t1,t2) -> Json.Encode.list identity [(jsonEncParticipanteId) t1,(localEncoder_a) t2])) val



type alias Netos a = (PorParticipante a)

jsonDecNetos : Json.Decode.Decoder a -> Json.Decode.Decoder ( Netos a )
jsonDecNetos localDecoder_a =
    jsonDecPorParticipante (localDecoder_a)

jsonEncNetos : (a -> Value) -> Netos a -> Value
jsonEncNetos localEncoder_a val = (jsonEncPorParticipante (localEncoder_a)) val



type alias PorMoneda a = (List (Moneda, a))

jsonDecPorMoneda : Json.Decode.Decoder a -> Json.Decode.Decoder ( PorMoneda a )
jsonDecPorMoneda localDecoder_a =
    Json.Decode.list (Json.Decode.map2 tuple2 (Json.Decode.index 0 (jsonDecMoneda)) (Json.Decode.index 1 (localDecoder_a)))

jsonEncPorMoneda : (a -> Value) -> PorMoneda a -> Value
jsonEncPorMoneda localEncoder_a val = (Json.Encode.list (\(t1,t2) -> Json.Encode.list identity [(jsonEncMoneda) t1,(localEncoder_a) t2])) val



type alias TasaDeCambio  =
   { id: ULID
   , unaMoneda: Moneda
   , otraMoneda: Moneda
   , unMonto: Monto
   , otroMonto: Monto
   }

jsonDecTasaDeCambio : Json.Decode.Decoder ( TasaDeCambio )
jsonDecTasaDeCambio =
   Json.Decode.succeed TasaDeCambio
   |> required "id" (jsonDecULID)
   |> required "unaMoneda" (jsonDecMoneda)
   |> required "otraMoneda" (jsonDecMoneda)
   |> required "unMonto" (jsonDecMonto)
   |> required "otroMonto" (jsonDecMonto)

jsonEncTasaDeCambio : TasaDeCambio -> Value
jsonEncTasaDeCambio  val =
   Json.Encode.object
   [ ("id", jsonEncULID val.id)
   , ("unaMoneda", jsonEncMoneda val.unaMoneda)
   , ("otraMoneda", jsonEncMoneda val.otraMoneda)
   , ("unMonto", jsonEncMonto val.unMonto)
   , ("otroMonto", jsonEncMonto val.otroMonto)
   ]



type alias ConsolidadoNetos  =
   { moneda: Moneda
   , netos: (Netos Monto)
   , monedasConvertidas: (List Moneda)
   , monedasSinTasa: (List Moneda)
   }

jsonDecConsolidadoNetos : Json.Decode.Decoder ( ConsolidadoNetos )
jsonDecConsolidadoNetos =
   Json.Decode.succeed ConsolidadoNetos
   |> required "moneda" (jsonDecMoneda)
   |> required "netos" (jsonDecNetos (jsonDecMonto))
   |> required "monedasConvertidas" (Json.Decode.list (jsonDecMoneda))
   |> required "monedasSinTasa" (Json.Decode.list (jsonDecMoneda))

jsonEncConsolidadoNetos : ConsolidadoNetos -> Value
jsonEncConsolidadoNetos  val =
   Json.Encode.object
   [ ("moneda", jsonEncMoneda val.moneda)
   , ("netos", (jsonEncNetos (jsonEncMonto)) val.netos)
   , ("monedasConvertidas", (Json.Encode.list jsonEncMoneda) val.monedasConvertidas)
   , ("monedasSinTasa", (Json.Encode.list jsonEncMoneda) val.monedasSinTasa)
   ]



type Moneda  =
    ARS 
    | USD 
    | EUR 
    | BRL 
    | UYU 
    | CLP 
    | GBP 

jsonDecMoneda : Json.Decode.Decoder ( Moneda )
jsonDecMoneda = 
    let jsonDecDictMoneda = Dict.fromList [("ARS", ARS), ("USD", USD), ("EUR", EUR), ("BRL", BRL), ("UYU", UYU), ("CLP", CLP), ("GBP", GBP)]
    in  decodeSumUnaries "Moneda" jsonDecDictMoneda

jsonEncMoneda : Moneda -> Value
jsonEncMoneda  val =
    case val of
        ARS -> Json.Encode.string "ARS"
        USD -> Json.Encode.string "USD"
        EUR -> Json.Encode.string "EUR"
        BRL -> Json.Encode.string "BRL"
        UYU -> Json.Encode.string "UYU"
        CLP -> Json.Encode.string "CLP"
        GBP -> Json.Encode.string "GBP"



type alias ResumenPago  =
   { resumen: ResumenNetos
   , resumenPagadores: ResumenNetos
   , resumenDeudores: ResumenNetos
   }

jsonDecResumenPago : Json.Decode.Decoder ( ResumenPago )
jsonDecResumenPago =
   Json.Decode.succeed ResumenPago
   |> required "resumen" (jsonDecResumenNetos)
   |> required "resumenPagadores" (jsonDecResumenNetos)
   |> required "resumenDeudores" (jsonDecResumenNetos)

jsonEncResumenPago : ResumenPago -> Value
jsonEncResumenPago  val =
   Json.Encode.object
   [ ("resumen", jsonEncResumenNetos val.resumen)
   , ("resumenPagadores", jsonEncResumenNetos val.resumenPagadores)
   , ("resumenDeudores", jsonEncResumenNetos val.resumenDeudores)
   ]



type alias ResumenNetos  =
   { total: Monto
   , netos: (Netos Monto)
   , errores: (List ErrorResumen)
   }

jsonDecResumenNetos : Json.Decode.Decoder ( ResumenNetos )
jsonDecResumenNetos =
   Json.Decode.succeed ResumenNetos
   |> required "total" (jsonDecMonto)
   |> required "netos" (jsonDecNetos (jsonDecMonto))
   |> required "errores" (Json.Decode.list (jsonDecErrorResumen))

jsonEncResumenNetos : ResumenNetos -> Value
jsonEncResumenNetos  val =
   Json.Encode.object
   [ ("total", jsonEncMonto val.total)
   , ("netos", (jsonEncNetos (jsonEncMonto)) val.netos)
   , ("errores", (Json.Encode.list jsonEncErrorResumen) val.errores)
   ]



type TipoErrorResumen  =
    ErrorRepartijaSinItems 
    | ErrorRepartijaTotalItemsNoCoincide Monto Monto
    | ErrorRepartijaSinClaims 
    | ErrorRepartijaItemsSinReclamar (List String) Monto
    | ErrorRepartijaItemsReclamadosDeFormaMixta (List String)
    | ErrorRepartijaTotalReclamadoNoCoincide Monto Monto
    | ErrorPartesVacias 
    | ErrorPartesMontoFijoSuperaTotal Monto Monto
    | ErrorPartesTotalNoCoincide Monto Monto
    | ErrorNoCalculado 

jsonDecTipoErrorResumen : Json.Decode.Decoder ( TipoErrorResumen )
jsonDecTipoErrorResumen =
    let jsonDecDictTipoErrorResumen = Dict.fromList
            [ ("ErrorRepartijaSinItems", Json.Decode.lazy (\_ -> Json.Decode.succeed ErrorRepartijaSinItems))
            , ("ErrorRepartijaTotalItemsNoCoincide", Json.Decode.lazy (\_ -> Json.Decode.map2 ErrorRepartijaTotalItemsNoCoincide (Json.Decode.index 0 (jsonDecMonto)) (Json.Decode.index 1 (jsonDecMonto))))
            , ("ErrorRepartijaSinClaims", Json.Decode.lazy (\_ -> Json.Decode.succeed ErrorRepartijaSinClaims))
            , ("ErrorRepartijaItemsSinReclamar", Json.Decode.lazy (\_ -> Json.Decode.map2 ErrorRepartijaItemsSinReclamar (Json.Decode.index 0 (Json.Decode.list (Json.Decode.string))) (Json.Decode.index 1 (jsonDecMonto))))
            , ("ErrorRepartijaItemsReclamadosDeFormaMixta", Json.Decode.lazy (\_ -> Json.Decode.map ErrorRepartijaItemsReclamadosDeFormaMixta (Json.Decode.list (Json.Decode.string))))
            , ("ErrorRepartijaTotalReclamadoNoCoincide", Json.Decode.lazy (\_ -> Json.Decode.map2 ErrorRepartijaTotalReclamadoNoCoincide (Json.Decode.index 0 (jsonDecMonto)) (Json.Decode.index 1 (jsonDecMonto))))
            , ("ErrorPartesVacias", Json.Decode.lazy (\_ -> Json.Decode.succeed ErrorPartesVacias))
            , ("ErrorPartesMontoFijoSuperaTotal", Json.Decode.lazy (\_ -> Json.Decode.map2 ErrorPartesMontoFijoSuperaTotal (Json.Decode.index 0 (jsonDecMonto)) (Json.Decode.index 1 (jsonDecMonto))))
            , ("ErrorPartesTotalNoCoincide", Json.Decode.lazy (\_ -> Json.Decode.map2 ErrorPartesTotalNoCoincide (Json.Decode.index 0 (jsonDecMonto)) (Json.Decode.index 1 (jsonDecMonto))))
            , ("ErrorNoCalculado", Json.Decode.lazy (\_ -> Json.Decode.succeed ErrorNoCalculado))
            ]
    in  decodeSumObjectWithSingleField  "TipoErrorResumen" jsonDecDictTipoErrorResumen

jsonEncTipoErrorResumen : TipoErrorResumen -> Value
jsonEncTipoErrorResumen  val =
    let keyval v = case v of
                    ErrorRepartijaSinItems  -> ("ErrorRepartijaSinItems", encodeValue (Json.Encode.list identity []))
                    ErrorRepartijaTotalItemsNoCoincide v1 v2 -> ("ErrorRepartijaTotalItemsNoCoincide", encodeValue (Json.Encode.list identity [jsonEncMonto v1, jsonEncMonto v2]))
                    ErrorRepartijaSinClaims  -> ("ErrorRepartijaSinClaims", encodeValue (Json.Encode.list identity []))
                    ErrorRepartijaItemsSinReclamar v1 v2 -> ("ErrorRepartijaItemsSinReclamar", encodeValue (Json.Encode.list identity [(Json.Encode.list Json.Encode.string) v1, jsonEncMonto v2]))
                    ErrorRepartijaItemsReclamadosDeFormaMixta v1 -> ("ErrorRepartijaItemsReclamadosDeFormaMixta", encodeValue ((Json.Encode.list Json.Encode.string) v1))
                    ErrorRepartijaTotalReclamadoNoCoincide v1 v2 -> ("ErrorRepartijaTotalReclamadoNoCoincide", encodeValue (Json.Encode.list identity [jsonEncMonto v1, jsonEncMonto v2]))
                    ErrorPartesVacias  -> ("ErrorPartesVacias", encodeValue (Json.Encode.list identity []))
                    ErrorPartesMontoFijoSuperaTotal v1 v2 -> ("ErrorPartesMontoFijoSuperaTotal", encodeValue (Json.Encode.list identity [jsonEncMonto v1, jsonEncMonto v2]))
                    ErrorPartesTotalNoCoincide v1 v2 -> ("ErrorPartesTotalNoCoincide", encodeValue (Json.Encode.list identity [jsonEncMonto v1, jsonEncMonto v2]))
                    ErrorNoCalculado  -> ("ErrorNoCalculado", encodeValue (Json.Encode.list identity []))
    in encodeSumObjectWithSingleField keyval val



type alias ErrorResumen  =
   { objeto: (List String)
   , tipo: TipoErrorResumen
   }

jsonDecErrorResumen : Json.Decode.Decoder ( ErrorResumen )
jsonDecErrorResumen =
   Json.Decode.succeed ErrorResumen
   |> required "objeto" (Json.Decode.list (Json.Decode.string))
   |> required "tipo" (jsonDecTipoErrorResumen)

jsonEncErrorResumen : ErrorResumen -> Value
jsonEncErrorResumen  val =
   Json.Encode.object
   [ ("objeto", (Json.Encode.list Json.Encode.string) val.objeto)
   , ("tipo", jsonEncTipoErrorResumen val.tipo)
   ]



type alias Grupo  =
   { id: ULID
   , nombre: String
   , participantes: (List Participante)
   , congeladoAt: (Maybe Posix)
   , monedaPorDefecto: Moneda
   , tasasDeCambio: (List TasaDeCambio)
   , monedasConPagos: (List Moneda)
   }

jsonDecGrupo : Json.Decode.Decoder ( Grupo )
jsonDecGrupo =
   Json.Decode.succeed Grupo
   |> required "id" (jsonDecULID)
   |> required "nombre" (Json.Decode.string)
   |> required "participantes" (Json.Decode.list (jsonDecParticipante))
   |> fnullable "congeladoAt" (jsonDecPosix)
   |> required "monedaPorDefecto" (jsonDecMoneda)
   |> required "tasasDeCambio" (Json.Decode.list (jsonDecTasaDeCambio))
   |> required "monedasConPagos" (Json.Decode.list (jsonDecMoneda))

jsonEncGrupo : Grupo -> Value
jsonEncGrupo  val =
   Json.Encode.object
   [ ("id", jsonEncULID val.id)
   , ("nombre", Json.Encode.string val.nombre)
   , ("participantes", (Json.Encode.list jsonEncParticipante) val.participantes)
   , ("congeladoAt", (maybeEncode (jsonEncPosix)) val.congeladoAt)
   , ("monedaPorDefecto", jsonEncMoneda val.monedaPorDefecto)
   , ("tasasDeCambio", (Json.Encode.list jsonEncTasaDeCambio) val.tasasDeCambio)
   , ("monedasConPagos", (Json.Encode.list jsonEncMoneda) val.monedasConPagos)
   ]



type alias GrupoParaUsuario  =
   { id: ULID
   , nombre: String
   , monedaPorDefecto: Moneda
   , estado: EstadoParaUsuario
   , novedades: Int
   }

jsonDecGrupoParaUsuario : Json.Decode.Decoder ( GrupoParaUsuario )
jsonDecGrupoParaUsuario =
   Json.Decode.succeed GrupoParaUsuario
   |> required "id" (jsonDecULID)
   |> required "nombre" (Json.Decode.string)
   |> required "monedaPorDefecto" (jsonDecMoneda)
   |> required "estado" (jsonDecEstadoParaUsuario)
   |> required "novedades" (Json.Decode.int)

jsonEncGrupoParaUsuario : GrupoParaUsuario -> Value
jsonEncGrupoParaUsuario  val =
   Json.Encode.object
   [ ("id", jsonEncULID val.id)
   , ("nombre", Json.Encode.string val.nombre)
   , ("monedaPorDefecto", jsonEncMoneda val.monedaPorDefecto)
   , ("estado", jsonEncEstadoParaUsuario val.estado)
   , ("novedades", Json.Encode.int val.novedades)
   ]



type alias GrupoConNombre  =
   { id: ULID
   , nombre: String
   }

jsonDecGrupoConNombre : Json.Decode.Decoder ( GrupoConNombre )
jsonDecGrupoConNombre =
   Json.Decode.succeed GrupoConNombre
   |> required "id" (jsonDecULID)
   |> required "nombre" (Json.Decode.string)

jsonEncGrupoConNombre : GrupoConNombre -> Value
jsonEncGrupoConNombre  val =
   Json.Encode.object
   [ ("id", jsonEncULID val.id)
   , ("nombre", Json.Encode.string val.nombre)
   ]



type EstadoParaUsuario  =
    EnGrupoAbierto AbiertoParaUsuario
    | EnGrupoCongelado CongeladoParaUsuario

jsonDecEstadoParaUsuario : Json.Decode.Decoder ( EstadoParaUsuario )
jsonDecEstadoParaUsuario =
    let jsonDecDictEstadoParaUsuario = Dict.fromList
            [ ("EnGrupoAbierto", Json.Decode.lazy (\_ -> Json.Decode.map EnGrupoAbierto (jsonDecAbiertoParaUsuario)))
            , ("EnGrupoCongelado", Json.Decode.lazy (\_ -> Json.Decode.map EnGrupoCongelado (jsonDecCongeladoParaUsuario)))
            ]
    in  decodeSumObjectWithSingleField  "EstadoParaUsuario" jsonDecDictEstadoParaUsuario

jsonEncEstadoParaUsuario : EstadoParaUsuario -> Value
jsonEncEstadoParaUsuario  val =
    let keyval v = case v of
                    EnGrupoAbierto v1 -> ("EnGrupoAbierto", encodeValue (jsonEncAbiertoParaUsuario v1))
                    EnGrupoCongelado v1 -> ("EnGrupoCongelado", encodeValue (jsonEncCongeladoParaUsuario v1))
    in encodeSumObjectWithSingleField keyval val



type alias AbiertoParaUsuario  =
   { neto: (PorMoneda Monto)
   , cantidadPagos: Int
   , cantidadPagosInvalidos: Int
   }

jsonDecAbiertoParaUsuario : Json.Decode.Decoder ( AbiertoParaUsuario )
jsonDecAbiertoParaUsuario =
   Json.Decode.succeed AbiertoParaUsuario
   |> required "neto" (jsonDecPorMoneda (jsonDecMonto))
   |> required "cantidadPagos" (Json.Decode.int)
   |> required "cantidadPagosInvalidos" (Json.Decode.int)

jsonEncAbiertoParaUsuario : AbiertoParaUsuario -> Value
jsonEncAbiertoParaUsuario  val =
   Json.Encode.object
   [ ("neto", (jsonEncPorMoneda (jsonEncMonto)) val.neto)
   , ("cantidadPagos", Json.Encode.int val.cantidadPagos)
   , ("cantidadPagosInvalidos", Json.Encode.int val.cantidadPagosInvalidos)
   ]



type alias CongeladoParaUsuario  =
   { aCobrar: (PorMoneda Monto)
   , aPagar: (PorMoneda Monto)
   }

jsonDecCongeladoParaUsuario : Json.Decode.Decoder ( CongeladoParaUsuario )
jsonDecCongeladoParaUsuario =
   Json.Decode.succeed CongeladoParaUsuario
   |> required "aCobrar" (jsonDecPorMoneda (jsonDecMonto))
   |> required "aPagar" (jsonDecPorMoneda (jsonDecMonto))

jsonEncCongeladoParaUsuario : CongeladoParaUsuario -> Value
jsonEncCongeladoParaUsuario  val =
   Json.Encode.object
   [ ("aCobrar", (jsonEncPorMoneda (jsonEncMonto)) val.aCobrar)
   , ("aPagar", (jsonEncPorMoneda (jsonEncMonto)) val.aPagar)
   ]



type alias Participante  =
   { id: ULID
   , nombre: String
   , user: (Maybe User)
   , datosDeCobro: (Maybe String)
   }

jsonDecParticipante : Json.Decode.Decoder ( Participante )
jsonDecParticipante =
   Json.Decode.succeed Participante
   |> required "id" (jsonDecULID)
   |> required "nombre" (Json.Decode.string)
   |> fnullable "user" (jsonDecUser)
   |> fnullable "datosDeCobro" (Json.Decode.string)

jsonEncParticipante : Participante -> Value
jsonEncParticipante  val =
   Json.Encode.object
   [ ("id", jsonEncULID val.id)
   , ("nombre", Json.Encode.string val.nombre)
   , ("user", (maybeEncode (jsonEncUser)) val.user)
   , ("datosDeCobro", (maybeEncode (Json.Encode.string)) val.datosDeCobro)
   ]



type alias Transferencia  =
   { id: ULID
   , from: ParticipanteId
   , to: ParticipanteId
   , monto: Monto
   , moneda: Moneda
   , saldadaAt: (Maybe Posix)
   }

jsonDecTransferencia : Json.Decode.Decoder ( Transferencia )
jsonDecTransferencia =
   Json.Decode.succeed Transferencia
   |> required "id" (jsonDecULID)
   |> required "from" (jsonDecParticipanteId)
   |> required "to" (jsonDecParticipanteId)
   |> required "monto" (jsonDecMonto)
   |> required "moneda" (jsonDecMoneda)
   |> fnullable "saldadaAt" (jsonDecPosix)

jsonEncTransferencia : Transferencia -> Value
jsonEncTransferencia  val =
   Json.Encode.object
   [ ("id", jsonEncULID val.id)
   , ("from", jsonEncParticipanteId val.from)
   , ("to", jsonEncParticipanteId val.to)
   , ("monto", jsonEncMonto val.monto)
   , ("moneda", jsonEncMoneda val.moneda)
   , ("saldadaAt", (maybeEncode (jsonEncPosix)) val.saldadaAt)
   ]



type alias NuevaTransferenciaParams  =
   { from: ParticipanteId
   , to: ParticipanteId
   , monto: Monto
   , moneda: Moneda
   }

jsonDecNuevaTransferenciaParams : Json.Decode.Decoder ( NuevaTransferenciaParams )
jsonDecNuevaTransferenciaParams =
   Json.Decode.succeed NuevaTransferenciaParams
   |> required "from" (jsonDecParticipanteId)
   |> required "to" (jsonDecParticipanteId)
   |> required "monto" (jsonDecMonto)
   |> required "moneda" (jsonDecMoneda)

jsonEncNuevaTransferenciaParams : NuevaTransferenciaParams -> Value
jsonEncNuevaTransferenciaParams  val =
   Json.Encode.object
   [ ("from", jsonEncParticipanteId val.from)
   , ("to", jsonEncParticipanteId val.to)
   , ("monto", jsonEncMonto val.monto)
   , ("moneda", jsonEncMoneda val.moneda)
   ]



type alias Pago  =
   { pagoId: ULID
   , monto: Monto
   , moneda: Moneda
   , nombre: String
   , fecha: Day
   , pagadores: Distribucion
   , deudores: Distribucion
   }

jsonDecPago : Json.Decode.Decoder ( Pago )
jsonDecPago =
   Json.Decode.succeed Pago
   |> required "pagoId" (jsonDecULID)
   |> required "monto" (jsonDecMonto)
   |> required "moneda" (jsonDecMoneda)
   |> required "nombre" (Json.Decode.string)
   |> required "fecha" (jsonDecDay)
   |> required "pagadores" (jsonDecDistribucion)
   |> required "deudores" (jsonDecDistribucion)

jsonEncPago : Pago -> Value
jsonEncPago  val =
   Json.Encode.object
   [ ("pagoId", jsonEncULID val.pagoId)
   , ("monto", jsonEncMonto val.monto)
   , ("moneda", jsonEncMoneda val.moneda)
   , ("nombre", Json.Encode.string val.nombre)
   , ("fecha", jsonEncDay val.fecha)
   , ("pagadores", jsonEncDistribucion val.pagadores)
   , ("deudores", jsonEncDistribucion val.deudores)
   ]



type alias Cambio a =
   { antes: a
   , despues: a
   }

jsonDecCambio : Json.Decode.Decoder a -> Json.Decode.Decoder ( Cambio a )
jsonDecCambio localDecoder_a =
   Json.Decode.succeed Cambio
   |> required "antes" (localDecoder_a)
   |> required "despues" (localDecoder_a)

jsonEncCambio : (a -> Value) -> Cambio a -> Value
jsonEncCambio localEncoder_a val =
   Json.Encode.object
   [ ("antes", localEncoder_a val.antes)
   , ("despues", localEncoder_a val.despues)
   ]



type alias TasaDeEvento  =
   { unaMoneda: Moneda
   , otraMoneda: Moneda
   , unMonto: Monto
   , otroMonto: Monto
   }

jsonDecTasaDeEvento : Json.Decode.Decoder ( TasaDeEvento )
jsonDecTasaDeEvento =
   Json.Decode.succeed TasaDeEvento
   |> required "unaMoneda" (jsonDecMoneda)
   |> required "otraMoneda" (jsonDecMoneda)
   |> required "unMonto" (jsonDecMonto)
   |> required "otroMonto" (jsonDecMonto)

jsonEncTasaDeEvento : TasaDeEvento -> Value
jsonEncTasaDeEvento  val =
   Json.Encode.object
   [ ("unaMoneda", jsonEncMoneda val.unaMoneda)
   , ("otraMoneda", jsonEncMoneda val.otraMoneda)
   , ("unMonto", jsonEncMonto val.unMonto)
   , ("otroMonto", jsonEncMonto val.otroMonto)
   ]



type alias RefParticipante  =
   { id: ULID
   , nombre: String
   }

jsonDecRefParticipante : Json.Decode.Decoder ( RefParticipante )
jsonDecRefParticipante =
   Json.Decode.succeed RefParticipante
   |> required "id" (jsonDecULID)
   |> required "nombre" (Json.Decode.string)

jsonEncRefParticipante : RefParticipante -> Value
jsonEncRefParticipante  val =
   Json.Encode.object
   [ ("id", jsonEncULID val.id)
   , ("nombre", Json.Encode.string val.nombre)
   ]



type alias RefPago  =
   { id: ULID
   , nombre: String
   , moneda: Moneda
   }

jsonDecRefPago : Json.Decode.Decoder ( RefPago )
jsonDecRefPago =
   Json.Decode.succeed RefPago
   |> required "id" (jsonDecULID)
   |> required "nombre" (Json.Decode.string)
   |> required "moneda" (jsonDecMoneda)

jsonEncRefPago : RefPago -> Value
jsonEncRefPago  val =
   Json.Encode.object
   [ ("id", jsonEncULID val.id)
   , ("nombre", Json.Encode.string val.nombre)
   , ("moneda", jsonEncMoneda val.moneda)
   ]



type alias RefItem  =
   { id: ULID
   , nombre: String
   }

jsonDecRefItem : Json.Decode.Decoder ( RefItem )
jsonDecRefItem =
   Json.Decode.succeed RefItem
   |> required "id" (jsonDecULID)
   |> required "nombre" (Json.Decode.string)

jsonEncRefItem : RefItem -> Value
jsonEncRefItem  val =
   Json.Encode.object
   [ ("id", jsonEncULID val.id)
   , ("nombre", Json.Encode.string val.nombre)
   ]



type alias Actor  =
   { userId: (Maybe ULID)
   , participante: (Maybe ULID)
   }

jsonDecActor : Json.Decode.Decoder ( Actor )
jsonDecActor =
   Json.Decode.succeed Actor
   |> fnullable "userId" (jsonDecULID)
   |> fnullable "participante" (jsonDecULID)

jsonEncActor : Actor -> Value
jsonEncActor  val =
   Json.Encode.object
   [ ("userId", (maybeEncode (jsonEncULID)) val.userId)
   , ("participante", (maybeEncode (jsonEncULID)) val.participante)
   ]



type alias DatosDeGrupo  =
   { nombre: String
   , monedaPorDefecto: Moneda
   , participantes: (List AltaDeParticipante)
   }

jsonDecDatosDeGrupo : Json.Decode.Decoder ( DatosDeGrupo )
jsonDecDatosDeGrupo =
   Json.Decode.succeed DatosDeGrupo
   |> required "nombre" (Json.Decode.string)
   |> required "monedaPorDefecto" (jsonDecMoneda)
   |> required "participantes" (Json.Decode.list (jsonDecAltaDeParticipante))

jsonEncDatosDeGrupo : DatosDeGrupo -> Value
jsonEncDatosDeGrupo  val =
   Json.Encode.object
   [ ("nombre", Json.Encode.string val.nombre)
   , ("monedaPorDefecto", jsonEncMoneda val.monedaPorDefecto)
   , ("participantes", (Json.Encode.list jsonEncAltaDeParticipante) val.participantes)
   ]



type alias EdicionDeGrupo  =
   { nombre: (Maybe (Cambio String))
   , monedaPorDefecto: (Maybe (Cambio Moneda))
   }

jsonDecEdicionDeGrupo : Json.Decode.Decoder ( EdicionDeGrupo )
jsonDecEdicionDeGrupo =
   Json.Decode.succeed EdicionDeGrupo
   |> fnullable "nombre" (jsonDecCambio (Json.Decode.string))
   |> fnullable "monedaPorDefecto" (jsonDecCambio (jsonDecMoneda))

jsonEncEdicionDeGrupo : EdicionDeGrupo -> Value
jsonEncEdicionDeGrupo  val =
   Json.Encode.object
   [ ("nombre", (maybeEncode ((jsonEncCambio (Json.Encode.string)))) val.nombre)
   , ("monedaPorDefecto", (maybeEncode ((jsonEncCambio (jsonEncMoneda)))) val.monedaPorDefecto)
   ]



type alias EdicionDeParticipante  =
   { participante: RefParticipante
   , nombre: (Maybe (Cambio String))
   , cambiaronDatosDeCobro: Bool
   }

jsonDecEdicionDeParticipante : Json.Decode.Decoder ( EdicionDeParticipante )
jsonDecEdicionDeParticipante =
   Json.Decode.succeed EdicionDeParticipante
   |> required "participante" (jsonDecRefParticipante)
   |> fnullable "nombre" (jsonDecCambio (Json.Decode.string))
   |> required "cambiaronDatosDeCobro" (Json.Decode.bool)

jsonEncEdicionDeParticipante : EdicionDeParticipante -> Value
jsonEncEdicionDeParticipante  val =
   Json.Encode.object
   [ ("participante", jsonEncRefParticipante val.participante)
   , ("nombre", (maybeEncode ((jsonEncCambio (Json.Encode.string)))) val.nombre)
   , ("cambiaronDatosDeCobro", Json.Encode.bool val.cambiaronDatosDeCobro)
   ]



type alias AltaDeParticipante  =
   { participante: RefParticipante
   , userId: (Maybe ULID)
   }

jsonDecAltaDeParticipante : Json.Decode.Decoder ( AltaDeParticipante )
jsonDecAltaDeParticipante =
   Json.Decode.succeed AltaDeParticipante
   |> required "participante" (jsonDecRefParticipante)
   |> fnullable "userId" (jsonDecULID)

jsonEncAltaDeParticipante : AltaDeParticipante -> Value
jsonEncAltaDeParticipante  val =
   Json.Encode.object
   [ ("participante", jsonEncRefParticipante val.participante)
   , ("userId", (maybeEncode (jsonEncULID)) val.userId)
   ]



type alias ReclamoDeParticipante  =
   { participante: RefParticipante
   , userId: ULID
   }

jsonDecReclamoDeParticipante : Json.Decode.Decoder ( ReclamoDeParticipante )
jsonDecReclamoDeParticipante =
   Json.Decode.succeed ReclamoDeParticipante
   |> required "participante" (jsonDecRefParticipante)
   |> required "userId" (jsonDecULID)

jsonEncReclamoDeParticipante : ReclamoDeParticipante -> Value
jsonEncReclamoDeParticipante  val =
   Json.Encode.object
   [ ("participante", jsonEncRefParticipante val.participante)
   , ("userId", jsonEncULID val.userId)
   ]



type alias PagadoYConsumidoDeParticipante  =
   { participante: ULID
   , pagado: Monto
   , consumido: Monto
   }

jsonDecPagadoYConsumidoDeParticipante : Json.Decode.Decoder ( PagadoYConsumidoDeParticipante )
jsonDecPagadoYConsumidoDeParticipante =
   Json.Decode.succeed PagadoYConsumidoDeParticipante
   |> required "participante" (jsonDecULID)
   |> required "pagado" (jsonDecMonto)
   |> required "consumido" (jsonDecMonto)

jsonEncPagadoYConsumidoDeParticipante : PagadoYConsumidoDeParticipante -> Value
jsonEncPagadoYConsumidoDeParticipante  val =
   Json.Encode.object
   [ ("participante", jsonEncULID val.participante)
   , ("pagado", jsonEncMonto val.pagado)
   , ("consumido", jsonEncMonto val.consumido)
   ]



type alias DatosDePago  =
   { id: ULID
   , nombre: String
   , monto: Monto
   , moneda: Moneda
   , fecha: Day
   , pagadoYConsumido: (List PagadoYConsumidoDeParticipante)
   }

jsonDecDatosDePago : Json.Decode.Decoder ( DatosDePago )
jsonDecDatosDePago =
   Json.Decode.succeed DatosDePago
   |> required "id" (jsonDecULID)
   |> required "nombre" (Json.Decode.string)
   |> required "monto" (jsonDecMonto)
   |> required "moneda" (jsonDecMoneda)
   |> required "fecha" (jsonDecDay)
   |> required "pagadoYConsumido" (Json.Decode.list (jsonDecPagadoYConsumidoDeParticipante))

jsonEncDatosDePago : DatosDePago -> Value
jsonEncDatosDePago  val =
   Json.Encode.object
   [ ("id", jsonEncULID val.id)
   , ("nombre", Json.Encode.string val.nombre)
   , ("monto", jsonEncMonto val.monto)
   , ("moneda", jsonEncMoneda val.moneda)
   , ("fecha", jsonEncDay val.fecha)
   , ("pagadoYConsumido", (Json.Encode.list jsonEncPagadoYConsumidoDeParticipante) val.pagadoYConsumido)
   ]



type alias CambioDePagadoYConsumido  =
   { participante: ULID
   , pagado: (Maybe (Cambio Monto))
   , consumido: (Maybe (Cambio Monto))
   }

jsonDecCambioDePagadoYConsumido : Json.Decode.Decoder ( CambioDePagadoYConsumido )
jsonDecCambioDePagadoYConsumido =
   Json.Decode.succeed CambioDePagadoYConsumido
   |> required "participante" (jsonDecULID)
   |> fnullable "pagado" (jsonDecCambio (jsonDecMonto))
   |> fnullable "consumido" (jsonDecCambio (jsonDecMonto))

jsonEncCambioDePagadoYConsumido : CambioDePagadoYConsumido -> Value
jsonEncCambioDePagadoYConsumido  val =
   Json.Encode.object
   [ ("participante", jsonEncULID val.participante)
   , ("pagado", (maybeEncode ((jsonEncCambio (jsonEncMonto)))) val.pagado)
   , ("consumido", (maybeEncode ((jsonEncCambio (jsonEncMonto)))) val.consumido)
   ]



type DistribucionDeEvento  =
    DistribucionPorPartes (List Parte)
    | DistribucionPorRepartija 

jsonDecDistribucionDeEvento : Json.Decode.Decoder ( DistribucionDeEvento )
jsonDecDistribucionDeEvento =
    let jsonDecDictDistribucionDeEvento = Dict.fromList
            [ ("DistribucionPorPartes", Json.Decode.lazy (\_ -> Json.Decode.map DistribucionPorPartes (Json.Decode.list (jsonDecParte))))
            , ("DistribucionPorRepartija", Json.Decode.lazy (\_ -> Json.Decode.succeed DistribucionPorRepartija))
            ]
    in  decodeSumObjectWithSingleField  "DistribucionDeEvento" jsonDecDictDistribucionDeEvento

jsonEncDistribucionDeEvento : DistribucionDeEvento -> Value
jsonEncDistribucionDeEvento  val =
    let keyval v = case v of
                    DistribucionPorPartes v1 -> ("DistribucionPorPartes", encodeValue ((Json.Encode.list jsonEncParte) v1))
                    DistribucionPorRepartija  -> ("DistribucionPorRepartija", encodeValue (Json.Encode.list identity []))
    in encodeSumObjectWithSingleField keyval val



type alias EdicionDePago  =
   { pago: RefPago
   , nombre: (Maybe (Cambio String))
   , monto: (Maybe (Cambio Monto))
   , moneda: (Maybe (Cambio Moneda))
   , fecha: (Maybe (Cambio Day))
   , pagadores: (Maybe (Cambio DistribucionDeEvento))
   , deudores: (Maybe (Cambio DistribucionDeEvento))
   , pagadoYConsumido: (List CambioDePagadoYConsumido)
   , participantes: (List ULID)
   }

jsonDecEdicionDePago : Json.Decode.Decoder ( EdicionDePago )
jsonDecEdicionDePago =
   Json.Decode.succeed EdicionDePago
   |> required "pago" (jsonDecRefPago)
   |> fnullable "nombre" (jsonDecCambio (Json.Decode.string))
   |> fnullable "monto" (jsonDecCambio (jsonDecMonto))
   |> fnullable "moneda" (jsonDecCambio (jsonDecMoneda))
   |> fnullable "fecha" (jsonDecCambio (jsonDecDay))
   |> fnullable "pagadores" (jsonDecCambio (jsonDecDistribucionDeEvento))
   |> fnullable "deudores" (jsonDecCambio (jsonDecDistribucionDeEvento))
   |> required "pagadoYConsumido" (Json.Decode.list (jsonDecCambioDePagadoYConsumido))
   |> required "participantes" (Json.Decode.list (jsonDecULID))

jsonEncEdicionDePago : EdicionDePago -> Value
jsonEncEdicionDePago  val =
   Json.Encode.object
   [ ("pago", jsonEncRefPago val.pago)
   , ("nombre", (maybeEncode ((jsonEncCambio (Json.Encode.string)))) val.nombre)
   , ("monto", (maybeEncode ((jsonEncCambio (jsonEncMonto)))) val.monto)
   , ("moneda", (maybeEncode ((jsonEncCambio (jsonEncMoneda)))) val.moneda)
   , ("fecha", (maybeEncode ((jsonEncCambio (jsonEncDay)))) val.fecha)
   , ("pagadores", (maybeEncode ((jsonEncCambio (jsonEncDistribucionDeEvento)))) val.pagadores)
   , ("deudores", (maybeEncode ((jsonEncCambio (jsonEncDistribucionDeEvento)))) val.deudores)
   , ("pagadoYConsumido", (Json.Encode.list jsonEncCambioDePagadoYConsumido) val.pagadoYConsumido)
   , ("participantes", (Json.Encode.list jsonEncULID) val.participantes)
   ]



type alias ReclamoDeItem  =
   { pago: RefPago
   , repartija: ULID
   , item: RefItem
   , participante: ULID
   , cantidad: (Maybe Int)
   , pagadoYConsumido: (List CambioDePagadoYConsumido)
   }

jsonDecReclamoDeItem : Json.Decode.Decoder ( ReclamoDeItem )
jsonDecReclamoDeItem =
   Json.Decode.succeed ReclamoDeItem
   |> required "pago" (jsonDecRefPago)
   |> required "repartija" (jsonDecULID)
   |> required "item" (jsonDecRefItem)
   |> required "participante" (jsonDecULID)
   |> fnullable "cantidad" (Json.Decode.int)
   |> required "pagadoYConsumido" (Json.Decode.list (jsonDecCambioDePagadoYConsumido))

jsonEncReclamoDeItem : ReclamoDeItem -> Value
jsonEncReclamoDeItem  val =
   Json.Encode.object
   [ ("pago", jsonEncRefPago val.pago)
   , ("repartija", jsonEncULID val.repartija)
   , ("item", jsonEncRefItem val.item)
   , ("participante", jsonEncULID val.participante)
   , ("cantidad", (maybeEncode (Json.Encode.int)) val.cantidad)
   , ("pagadoYConsumido", (Json.Encode.list jsonEncCambioDePagadoYConsumido) val.pagadoYConsumido)
   ]



type alias ReclamoDeNoConsumio  =
   { pago: RefPago
   , repartija: ULID
   , participante: ULID
   , pagadoYConsumido: (List CambioDePagadoYConsumido)
   }

jsonDecReclamoDeNoConsumio : Json.Decode.Decoder ( ReclamoDeNoConsumio )
jsonDecReclamoDeNoConsumio =
   Json.Decode.succeed ReclamoDeNoConsumio
   |> required "pago" (jsonDecRefPago)
   |> required "repartija" (jsonDecULID)
   |> required "participante" (jsonDecULID)
   |> required "pagadoYConsumido" (Json.Decode.list (jsonDecCambioDePagadoYConsumido))

jsonEncReclamoDeNoConsumio : ReclamoDeNoConsumio -> Value
jsonEncReclamoDeNoConsumio  val =
   Json.Encode.object
   [ ("pago", jsonEncRefPago val.pago)
   , ("repartija", jsonEncULID val.repartija)
   , ("participante", jsonEncULID val.participante)
   , ("pagadoYConsumido", (Json.Encode.list jsonEncCambioDePagadoYConsumido) val.pagadoYConsumido)
   ]



type AccionEnRepartija  =
    UnidadesAgregadas RefItem Int
    | UnidadesQuitadas RefItem Int
    | UnidadesSeparadas RefItem Int RefItem
    | RepartidoProporcionalmente RefItem
    | ItemAgregado RefItem Monto Int
    | ItemsUnidos RefItem RefItem String

jsonDecAccionEnRepartija : Json.Decode.Decoder ( AccionEnRepartija )
jsonDecAccionEnRepartija =
    let jsonDecDictAccionEnRepartija = Dict.fromList
            [ ("UnidadesAgregadas", Json.Decode.lazy (\_ -> Json.Decode.map2 UnidadesAgregadas (Json.Decode.index 0 (jsonDecRefItem)) (Json.Decode.index 1 (Json.Decode.int))))
            , ("UnidadesQuitadas", Json.Decode.lazy (\_ -> Json.Decode.map2 UnidadesQuitadas (Json.Decode.index 0 (jsonDecRefItem)) (Json.Decode.index 1 (Json.Decode.int))))
            , ("UnidadesSeparadas", Json.Decode.lazy (\_ -> Json.Decode.map3 UnidadesSeparadas (Json.Decode.index 0 (jsonDecRefItem)) (Json.Decode.index 1 (Json.Decode.int)) (Json.Decode.index 2 (jsonDecRefItem))))
            , ("RepartidoProporcionalmente", Json.Decode.lazy (\_ -> Json.Decode.map RepartidoProporcionalmente (jsonDecRefItem)))
            , ("ItemAgregado", Json.Decode.lazy (\_ -> Json.Decode.map3 ItemAgregado (Json.Decode.index 0 (jsonDecRefItem)) (Json.Decode.index 1 (jsonDecMonto)) (Json.Decode.index 2 (Json.Decode.int))))
            , ("ItemsUnidos", Json.Decode.lazy (\_ -> Json.Decode.map3 ItemsUnidos (Json.Decode.index 0 (jsonDecRefItem)) (Json.Decode.index 1 (jsonDecRefItem)) (Json.Decode.index 2 (Json.Decode.string))))
            ]
    in  decodeSumObjectWithSingleField  "AccionEnRepartija" jsonDecDictAccionEnRepartija

jsonEncAccionEnRepartija : AccionEnRepartija -> Value
jsonEncAccionEnRepartija  val =
    let keyval v = case v of
                    UnidadesAgregadas v1 v2 -> ("UnidadesAgregadas", encodeValue (Json.Encode.list identity [jsonEncRefItem v1, Json.Encode.int v2]))
                    UnidadesQuitadas v1 v2 -> ("UnidadesQuitadas", encodeValue (Json.Encode.list identity [jsonEncRefItem v1, Json.Encode.int v2]))
                    UnidadesSeparadas v1 v2 v3 -> ("UnidadesSeparadas", encodeValue (Json.Encode.list identity [jsonEncRefItem v1, Json.Encode.int v2, jsonEncRefItem v3]))
                    RepartidoProporcionalmente v1 -> ("RepartidoProporcionalmente", encodeValue (jsonEncRefItem v1))
                    ItemAgregado v1 v2 v3 -> ("ItemAgregado", encodeValue (Json.Encode.list identity [jsonEncRefItem v1, jsonEncMonto v2, Json.Encode.int v3]))
                    ItemsUnidos v1 v2 v3 -> ("ItemsUnidos", encodeValue (Json.Encode.list identity [jsonEncRefItem v1, jsonEncRefItem v2, Json.Encode.string v3]))
    in encodeSumObjectWithSingleField keyval val



type alias EdicionDeRepartija  =
   { pago: RefPago
   , repartija: ULID
   , accion: AccionEnRepartija
   , pagadoYConsumido: (List CambioDePagadoYConsumido)
   }

jsonDecEdicionDeRepartija : Json.Decode.Decoder ( EdicionDeRepartija )
jsonDecEdicionDeRepartija =
   Json.Decode.succeed EdicionDeRepartija
   |> required "pago" (jsonDecRefPago)
   |> required "repartija" (jsonDecULID)
   |> required "accion" (jsonDecAccionEnRepartija)
   |> required "pagadoYConsumido" (Json.Decode.list (jsonDecCambioDePagadoYConsumido))

jsonEncEdicionDeRepartija : EdicionDeRepartija -> Value
jsonEncEdicionDeRepartija  val =
   Json.Encode.object
   [ ("pago", jsonEncRefPago val.pago)
   , ("repartija", jsonEncULID val.repartija)
   , ("accion", jsonEncAccionEnRepartija val.accion)
   , ("pagadoYConsumido", (Json.Encode.list jsonEncCambioDePagadoYConsumido) val.pagadoYConsumido)
   ]



type alias CambioDeTasas  =
   { moneda: Moneda
   , tasas: (List TasaDeEvento)
   }

jsonDecCambioDeTasas : Json.Decode.Decoder ( CambioDeTasas )
jsonDecCambioDeTasas =
   Json.Decode.succeed CambioDeTasas
   |> required "moneda" (jsonDecMoneda)
   |> required "tasas" (Json.Decode.list (jsonDecTasaDeEvento))

jsonEncCambioDeTasas : CambioDeTasas -> Value
jsonEncCambioDeTasas  val =
   Json.Encode.object
   [ ("moneda", jsonEncMoneda val.moneda)
   , ("tasas", (Json.Encode.list jsonEncTasaDeEvento) val.tasas)
   ]



type alias DatosDeTransferencia  =
   { id: ULID
   , from: ULID
   , to: ULID
   , monto: Monto
   , moneda: Moneda
   }

jsonDecDatosDeTransferencia : Json.Decode.Decoder ( DatosDeTransferencia )
jsonDecDatosDeTransferencia =
   Json.Decode.succeed DatosDeTransferencia
   |> required "id" (jsonDecULID)
   |> required "from" (jsonDecULID)
   |> required "to" (jsonDecULID)
   |> required "monto" (jsonDecMonto)
   |> required "moneda" (jsonDecMoneda)

jsonEncDatosDeTransferencia : DatosDeTransferencia -> Value
jsonEncDatosDeTransferencia  val =
   Json.Encode.object
   [ ("id", jsonEncULID val.id)
   , ("from", jsonEncULID val.from)
   , ("to", jsonEncULID val.to)
   , ("monto", jsonEncMonto val.monto)
   , ("moneda", jsonEncMoneda val.moneda)
   ]



type alias EdicionDeTransferencia  =
   { transferencia: DatosDeTransferencia
   , from: (Maybe (Cambio ULID))
   , to: (Maybe (Cambio ULID))
   , monto: (Maybe (Cambio Monto))
   , moneda: (Maybe (Cambio Moneda))
   }

jsonDecEdicionDeTransferencia : Json.Decode.Decoder ( EdicionDeTransferencia )
jsonDecEdicionDeTransferencia =
   Json.Decode.succeed EdicionDeTransferencia
   |> required "transferencia" (jsonDecDatosDeTransferencia)
   |> fnullable "from" (jsonDecCambio (jsonDecULID))
   |> fnullable "to" (jsonDecCambio (jsonDecULID))
   |> fnullable "monto" (jsonDecCambio (jsonDecMonto))
   |> fnullable "moneda" (jsonDecCambio (jsonDecMoneda))

jsonEncEdicionDeTransferencia : EdicionDeTransferencia -> Value
jsonEncEdicionDeTransferencia  val =
   Json.Encode.object
   [ ("transferencia", jsonEncDatosDeTransferencia val.transferencia)
   , ("from", (maybeEncode ((jsonEncCambio (jsonEncULID)))) val.from)
   , ("to", (maybeEncode ((jsonEncCambio (jsonEncULID)))) val.to)
   , ("monto", (maybeEncode ((jsonEncCambio (jsonEncMonto)))) val.monto)
   , ("moneda", (maybeEncode ((jsonEncCambio (jsonEncMoneda)))) val.moneda)
   ]



type TipoEvento  =
    GrupoCreado DatosDeGrupo
    | GrupoEditado EdicionDeGrupo
    | GrupoCongelado 
    | GrupoDescongelado 
    | ParticipanteAgregado AltaDeParticipante
    | ParticipanteEditado EdicionDeParticipante
    | ParticipanteBorrado RefParticipante
    | ParticipanteReclamado ReclamoDeParticipante
    | ParticipanteLiberado ReclamoDeParticipante
    | PagoCreado DatosDePago
    | PagoEditado EdicionDePago
    | PagoBorrado DatosDePago
    | ItemReclamado ReclamoDeItem
    | ReclamoDeItemQuitado ReclamoDeItem
    | NoConsumioMarcado ReclamoDeNoConsumio
    | NoConsumioDesmarcado ReclamoDeNoConsumio
    | RepartijaEditada EdicionDeRepartija
    | TasasDeCambioActualizadas CambioDeTasas
    | TransferenciaCreada DatosDeTransferencia
    | TransferenciaEditada EdicionDeTransferencia
    | TransferenciaSaldada DatosDeTransferencia
    | TransferenciaDesaldada DatosDeTransferencia
    | TransferenciaBorrada DatosDeTransferencia

jsonDecTipoEvento : Json.Decode.Decoder ( TipoEvento )
jsonDecTipoEvento =
    let jsonDecDictTipoEvento = Dict.fromList
            [ ("GrupoCreado", Json.Decode.lazy (\_ -> Json.Decode.map GrupoCreado (jsonDecDatosDeGrupo)))
            , ("GrupoEditado", Json.Decode.lazy (\_ -> Json.Decode.map GrupoEditado (jsonDecEdicionDeGrupo)))
            , ("GrupoCongelado", Json.Decode.lazy (\_ -> Json.Decode.succeed GrupoCongelado))
            , ("GrupoDescongelado", Json.Decode.lazy (\_ -> Json.Decode.succeed GrupoDescongelado))
            , ("ParticipanteAgregado", Json.Decode.lazy (\_ -> Json.Decode.map ParticipanteAgregado (jsonDecAltaDeParticipante)))
            , ("ParticipanteEditado", Json.Decode.lazy (\_ -> Json.Decode.map ParticipanteEditado (jsonDecEdicionDeParticipante)))
            , ("ParticipanteBorrado", Json.Decode.lazy (\_ -> Json.Decode.map ParticipanteBorrado (jsonDecRefParticipante)))
            , ("ParticipanteReclamado", Json.Decode.lazy (\_ -> Json.Decode.map ParticipanteReclamado (jsonDecReclamoDeParticipante)))
            , ("ParticipanteLiberado", Json.Decode.lazy (\_ -> Json.Decode.map ParticipanteLiberado (jsonDecReclamoDeParticipante)))
            , ("PagoCreado", Json.Decode.lazy (\_ -> Json.Decode.map PagoCreado (jsonDecDatosDePago)))
            , ("PagoEditado", Json.Decode.lazy (\_ -> Json.Decode.map PagoEditado (jsonDecEdicionDePago)))
            , ("PagoBorrado", Json.Decode.lazy (\_ -> Json.Decode.map PagoBorrado (jsonDecDatosDePago)))
            , ("ItemReclamado", Json.Decode.lazy (\_ -> Json.Decode.map ItemReclamado (jsonDecReclamoDeItem)))
            , ("ReclamoDeItemQuitado", Json.Decode.lazy (\_ -> Json.Decode.map ReclamoDeItemQuitado (jsonDecReclamoDeItem)))
            , ("NoConsumioMarcado", Json.Decode.lazy (\_ -> Json.Decode.map NoConsumioMarcado (jsonDecReclamoDeNoConsumio)))
            , ("NoConsumioDesmarcado", Json.Decode.lazy (\_ -> Json.Decode.map NoConsumioDesmarcado (jsonDecReclamoDeNoConsumio)))
            , ("RepartijaEditada", Json.Decode.lazy (\_ -> Json.Decode.map RepartijaEditada (jsonDecEdicionDeRepartija)))
            , ("TasasDeCambioActualizadas", Json.Decode.lazy (\_ -> Json.Decode.map TasasDeCambioActualizadas (jsonDecCambioDeTasas)))
            , ("TransferenciaCreada", Json.Decode.lazy (\_ -> Json.Decode.map TransferenciaCreada (jsonDecDatosDeTransferencia)))
            , ("TransferenciaEditada", Json.Decode.lazy (\_ -> Json.Decode.map TransferenciaEditada (jsonDecEdicionDeTransferencia)))
            , ("TransferenciaSaldada", Json.Decode.lazy (\_ -> Json.Decode.map TransferenciaSaldada (jsonDecDatosDeTransferencia)))
            , ("TransferenciaDesaldada", Json.Decode.lazy (\_ -> Json.Decode.map TransferenciaDesaldada (jsonDecDatosDeTransferencia)))
            , ("TransferenciaBorrada", Json.Decode.lazy (\_ -> Json.Decode.map TransferenciaBorrada (jsonDecDatosDeTransferencia)))
            ]
    in  decodeSumObjectWithSingleField  "TipoEvento" jsonDecDictTipoEvento

jsonEncTipoEvento : TipoEvento -> Value
jsonEncTipoEvento  val =
    let keyval v = case v of
                    GrupoCreado v1 -> ("GrupoCreado", encodeValue (jsonEncDatosDeGrupo v1))
                    GrupoEditado v1 -> ("GrupoEditado", encodeValue (jsonEncEdicionDeGrupo v1))
                    GrupoCongelado  -> ("GrupoCongelado", encodeValue (Json.Encode.list identity []))
                    GrupoDescongelado  -> ("GrupoDescongelado", encodeValue (Json.Encode.list identity []))
                    ParticipanteAgregado v1 -> ("ParticipanteAgregado", encodeValue (jsonEncAltaDeParticipante v1))
                    ParticipanteEditado v1 -> ("ParticipanteEditado", encodeValue (jsonEncEdicionDeParticipante v1))
                    ParticipanteBorrado v1 -> ("ParticipanteBorrado", encodeValue (jsonEncRefParticipante v1))
                    ParticipanteReclamado v1 -> ("ParticipanteReclamado", encodeValue (jsonEncReclamoDeParticipante v1))
                    ParticipanteLiberado v1 -> ("ParticipanteLiberado", encodeValue (jsonEncReclamoDeParticipante v1))
                    PagoCreado v1 -> ("PagoCreado", encodeValue (jsonEncDatosDePago v1))
                    PagoEditado v1 -> ("PagoEditado", encodeValue (jsonEncEdicionDePago v1))
                    PagoBorrado v1 -> ("PagoBorrado", encodeValue (jsonEncDatosDePago v1))
                    ItemReclamado v1 -> ("ItemReclamado", encodeValue (jsonEncReclamoDeItem v1))
                    ReclamoDeItemQuitado v1 -> ("ReclamoDeItemQuitado", encodeValue (jsonEncReclamoDeItem v1))
                    NoConsumioMarcado v1 -> ("NoConsumioMarcado", encodeValue (jsonEncReclamoDeNoConsumio v1))
                    NoConsumioDesmarcado v1 -> ("NoConsumioDesmarcado", encodeValue (jsonEncReclamoDeNoConsumio v1))
                    RepartijaEditada v1 -> ("RepartijaEditada", encodeValue (jsonEncEdicionDeRepartija v1))
                    TasasDeCambioActualizadas v1 -> ("TasasDeCambioActualizadas", encodeValue (jsonEncCambioDeTasas v1))
                    TransferenciaCreada v1 -> ("TransferenciaCreada", encodeValue (jsonEncDatosDeTransferencia v1))
                    TransferenciaEditada v1 -> ("TransferenciaEditada", encodeValue (jsonEncEdicionDeTransferencia v1))
                    TransferenciaSaldada v1 -> ("TransferenciaSaldada", encodeValue (jsonEncDatosDeTransferencia v1))
                    TransferenciaDesaldada v1 -> ("TransferenciaDesaldada", encodeValue (jsonEncDatosDeTransferencia v1))
                    TransferenciaBorrada v1 -> ("TransferenciaBorrada", encodeValue (jsonEncDatosDeTransferencia v1))
    in encodeSumObjectWithSingleField keyval val



type alias EventoIlegible  =
   { tipo: String
   , contenido: String
   }

jsonDecEventoIlegible : Json.Decode.Decoder ( EventoIlegible )
jsonDecEventoIlegible =
   Json.Decode.succeed EventoIlegible
   |> required "tipo" (Json.Decode.string)
   |> required "contenido" (Json.Decode.string)

jsonEncEventoIlegible : EventoIlegible -> Value
jsonEncEventoIlegible  val =
   Json.Encode.object
   [ ("tipo", Json.Encode.string val.tipo)
   , ("contenido", Json.Encode.string val.contenido)
   ]



type LecturaDeEvento  =
    Legible TipoEvento
    | Ilegible EventoIlegible

jsonDecLecturaDeEvento : Json.Decode.Decoder ( LecturaDeEvento )
jsonDecLecturaDeEvento =
    let jsonDecDictLecturaDeEvento = Dict.fromList
            [ ("Legible", Json.Decode.lazy (\_ -> Json.Decode.map Legible (jsonDecTipoEvento)))
            , ("Ilegible", Json.Decode.lazy (\_ -> Json.Decode.map Ilegible (jsonDecEventoIlegible)))
            ]
    in  decodeSumObjectWithSingleField  "LecturaDeEvento" jsonDecDictLecturaDeEvento

jsonEncLecturaDeEvento : LecturaDeEvento -> Value
jsonEncLecturaDeEvento  val =
    let keyval v = case v of
                    Legible v1 -> ("Legible", encodeValue (jsonEncTipoEvento v1))
                    Ilegible v1 -> ("Ilegible", encodeValue (jsonEncEventoIlegible v1))
    in encodeSumObjectWithSingleField keyval val



type alias Evento  =
   { id: ULID
   , actor: Actor
   , evento: LecturaDeEvento
   , ocurridoAt: Posix
   }

jsonDecEvento : Json.Decode.Decoder ( Evento )
jsonDecEvento =
   Json.Decode.succeed Evento
   |> required "id" (jsonDecULID)
   |> required "actor" (jsonDecActor)
   |> required "evento" (jsonDecLecturaDeEvento)
   |> required "ocurridoAt" (jsonDecPosix)

jsonEncEvento : Evento -> Value
jsonEncEvento  val =
   Json.Encode.object
   [ ("id", jsonEncULID val.id)
   , ("actor", jsonEncActor val.actor)
   , ("evento", jsonEncLecturaDeEvento val.evento)
   , ("ocurridoAt", jsonEncPosix val.ocurridoAt)
   ]



type alias PaginaDeEventos  =
   { eventos: (List Evento)
   , siguiente: (Maybe ULID)
   }

jsonDecPaginaDeEventos : Json.Decode.Decoder ( PaginaDeEventos )
jsonDecPaginaDeEventos =
   Json.Decode.succeed PaginaDeEventos
   |> required "eventos" (Json.Decode.list (jsonDecEvento))
   |> fnullable "siguiente" (jsonDecULID)

jsonEncPaginaDeEventos : PaginaDeEventos -> Value
jsonEncPaginaDeEventos  val =
   Json.Encode.object
   [ ("eventos", (Json.Encode.list jsonEncEvento) val.eventos)
   , ("siguiente", (maybeEncode (jsonEncULID)) val.siguiente)
   ]



type alias Novedades  =
   { cantidad: Int
   , ultimoVisto: (Maybe ULID)
   }

jsonDecNovedades : Json.Decode.Decoder ( Novedades )
jsonDecNovedades =
   Json.Decode.succeed Novedades
   |> required "cantidad" (Json.Decode.int)
   |> fnullable "ultimoVisto" (jsonDecULID)

jsonEncNovedades : Novedades -> Value
jsonEncNovedades  val =
   Json.Encode.object
   [ ("cantidad", Json.Encode.int val.cantidad)
   , ("ultimoVisto", (maybeEncode (jsonEncULID)) val.ultimoVisto)
   ]



type alias ResumenGasto  =
   { pagado: (Netos Monto)
   , consumido: (Netos Monto)
   , errores: (List ErrorResumen)
   , participantesEnRepartija: (Maybe (List ParticipanteId))
   , noConsumieronEnRepartija: (List ParticipanteId)
   }

jsonDecResumenGasto : Json.Decode.Decoder ( ResumenGasto )
jsonDecResumenGasto =
   Json.Decode.succeed ResumenGasto
   |> required "pagado" (jsonDecNetos (jsonDecMonto))
   |> required "consumido" (jsonDecNetos (jsonDecMonto))
   |> required "errores" (Json.Decode.list (jsonDecErrorResumen))
   |> fnullable "participantesEnRepartija" (Json.Decode.list (jsonDecParticipanteId))
   |> required "noConsumieronEnRepartija" (Json.Decode.list (jsonDecParticipanteId))

jsonEncResumenGasto : ResumenGasto -> Value
jsonEncResumenGasto  val =
   Json.Encode.object
   [ ("pagado", (jsonEncNetos (jsonEncMonto)) val.pagado)
   , ("consumido", (jsonEncNetos (jsonEncMonto)) val.consumido)
   , ("errores", (Json.Encode.list jsonEncErrorResumen) val.errores)
   , ("participantesEnRepartija", (maybeEncode ((Json.Encode.list jsonEncParticipanteId))) val.participantesEnRepartija)
   , ("noConsumieronEnRepartija", (Json.Encode.list jsonEncParticipanteId) val.noConsumieronEnRepartija)
   ]



type alias ShallowPago  =
   { pagoId: ULID
   , nombre: String
   , monto: Monto
   , moneda: Moneda
   , fecha: Day
   , resumen: ResumenGastoForFrontend
   }

jsonDecShallowPago : Json.Decode.Decoder ( ShallowPago )
jsonDecShallowPago =
   Json.Decode.succeed ShallowPago
   |> required "pagoId" (jsonDecULID)
   |> required "nombre" (Json.Decode.string)
   |> required "monto" (jsonDecMonto)
   |> required "moneda" (jsonDecMoneda)
   |> required "fecha" (jsonDecDay)
   |> required "resumen" (jsonDecResumenGastoForFrontend)

jsonEncShallowPago : ShallowPago -> Value
jsonEncShallowPago  val =
   Json.Encode.object
   [ ("pagoId", jsonEncULID val.pagoId)
   , ("nombre", Json.Encode.string val.nombre)
   , ("monto", jsonEncMonto val.monto)
   , ("moneda", jsonEncMoneda val.moneda)
   , ("fecha", jsonEncDay val.fecha)
   , ("resumen", jsonEncResumenGastoForFrontend val.resumen)
   ]



type alias ResumenGastoForFrontend  =
   { errores: (List ErrorResumen)
   , participantesEnRepartija: (Maybe (List ParticipanteId))
   , noConsumieronEnRepartija: (List ParticipanteId)
   }

jsonDecResumenGastoForFrontend : Json.Decode.Decoder ( ResumenGastoForFrontend )
jsonDecResumenGastoForFrontend =
   Json.Decode.succeed ResumenGastoForFrontend
   |> required "errores" (Json.Decode.list (jsonDecErrorResumen))
   |> fnullable "participantesEnRepartija" (Json.Decode.list (jsonDecParticipanteId))
   |> required "noConsumieronEnRepartija" (Json.Decode.list (jsonDecParticipanteId))

jsonEncResumenGastoForFrontend : ResumenGastoForFrontend -> Value
jsonEncResumenGastoForFrontend  val =
   Json.Encode.object
   [ ("errores", (Json.Encode.list jsonEncErrorResumen) val.errores)
   , ("participantesEnRepartija", (maybeEncode ((Json.Encode.list jsonEncParticipanteId))) val.participantesEnRepartija)
   , ("noConsumieronEnRepartija", (Json.Encode.list jsonEncParticipanteId) val.noConsumieronEnRepartija)
   ]



type alias PagadoYConsumido  =
   { pagoId: ULID
   , pagado: Monto
   , consumido: Monto
   }

jsonDecPagadoYConsumido : Json.Decode.Decoder ( PagadoYConsumido )
jsonDecPagadoYConsumido =
   Json.Decode.succeed PagadoYConsumido
   |> required "pagoId" (jsonDecULID)
   |> required "pagado" (jsonDecMonto)
   |> required "consumido" (jsonDecMonto)

jsonEncPagadoYConsumido : PagadoYConsumido -> Value
jsonEncPagadoYConsumido  val =
   Json.Encode.object
   [ ("pagoId", jsonEncULID val.pagoId)
   , ("pagado", jsonEncMonto val.pagado)
   , ("consumido", jsonEncMonto val.consumido)
   ]



type Parte  =
    MontoFijo Monto ParticipanteId
    | Ponderado Int ParticipanteId
    | PonderadoYMontoFijo Monto Int ParticipanteId

jsonDecParte : Json.Decode.Decoder ( Parte )
jsonDecParte =
    let jsonDecDictParte = Dict.fromList
            [ ("MontoFijo", Json.Decode.lazy (\_ -> Json.Decode.map2 MontoFijo (Json.Decode.index 0 (jsonDecMonto)) (Json.Decode.index 1 (jsonDecParticipanteId))))
            , ("Ponderado", Json.Decode.lazy (\_ -> Json.Decode.map2 Ponderado (Json.Decode.index 0 (Json.Decode.int)) (Json.Decode.index 1 (jsonDecParticipanteId))))
            , ("PonderadoYMontoFijo", Json.Decode.lazy (\_ -> Json.Decode.map3 PonderadoYMontoFijo (Json.Decode.index 0 (jsonDecMonto)) (Json.Decode.index 1 (Json.Decode.int)) (Json.Decode.index 2 (jsonDecParticipanteId))))
            ]
    in  decodeSumObjectWithSingleField  "Parte" jsonDecDictParte

jsonEncParte : Parte -> Value
jsonEncParte  val =
    let keyval v = case v of
                    MontoFijo v1 v2 -> ("MontoFijo", encodeValue (Json.Encode.list identity [jsonEncMonto v1, jsonEncParticipanteId v2]))
                    Ponderado v1 v2 -> ("Ponderado", encodeValue (Json.Encode.list identity [Json.Encode.int v1, jsonEncParticipanteId v2]))
                    PonderadoYMontoFijo v1 v2 v3 -> ("PonderadoYMontoFijo", encodeValue (Json.Encode.list identity [jsonEncMonto v1, Json.Encode.int v2, jsonEncParticipanteId v3]))
    in encodeSumObjectWithSingleField keyval val



type alias ParticipanteId  = ULID

jsonDecParticipanteId : Json.Decode.Decoder ( ParticipanteId )
jsonDecParticipanteId =
    jsonDecULID

jsonEncParticipanteId : ParticipanteId -> Value
jsonEncParticipanteId  val = jsonEncULID val



type alias ULID  = String

jsonDecULID : Json.Decode.Decoder ( ULID )
jsonDecULID =
    Json.Decode.string

jsonEncULID : ULID -> Value
jsonEncULID  val = Json.Encode.string val



type alias Monto  =
   { lugaresDespuesDeLaComa: Int
   , valor: Int
   }

jsonDecMonto : Json.Decode.Decoder ( Monto )
jsonDecMonto =
   Json.Decode.succeed Monto
   |> required "lugaresDespuesDeLaComa" (Json.Decode.int)
   |> required "valor" (Json.Decode.int)

jsonEncMonto : Monto -> Value
jsonEncMonto  val =
   Json.Encode.object
   [ ("lugaresDespuesDeLaComa", Json.Encode.int val.lugaresDespuesDeLaComa)
   , ("valor", Json.Encode.int val.valor)
   ]



type alias Distribucion  =
   { id: ULID
   , tipo: TipoDistribucion
   }

jsonDecDistribucion : Json.Decode.Decoder ( Distribucion )
jsonDecDistribucion =
   Json.Decode.succeed Distribucion
   |> required "id" (jsonDecULID)
   |> required "tipo" (jsonDecTipoDistribucion)

jsonEncDistribucion : Distribucion -> Value
jsonEncDistribucion  val =
   Json.Encode.object
   [ ("id", jsonEncULID val.id)
   , ("tipo", jsonEncTipoDistribucion val.tipo)
   ]



type TipoDistribucion  =
    TipoDistribucionRepartija Repartija
    | TipoDistribucionPartes DistribucionPartes

jsonDecTipoDistribucion : Json.Decode.Decoder ( TipoDistribucion )
jsonDecTipoDistribucion =
    let jsonDecDictTipoDistribucion = Dict.fromList
            [ ("TipoDistribucionRepartija", Json.Decode.lazy (\_ -> Json.Decode.map TipoDistribucionRepartija (jsonDecRepartija)))
            , ("TipoDistribucionPartes", Json.Decode.lazy (\_ -> Json.Decode.map TipoDistribucionPartes (jsonDecDistribucionPartes)))
            ]
    in  decodeSumObjectWithSingleField  "TipoDistribucion" jsonDecDictTipoDistribucion

jsonEncTipoDistribucion : TipoDistribucion -> Value
jsonEncTipoDistribucion  val =
    let keyval v = case v of
                    TipoDistribucionRepartija v1 -> ("TipoDistribucionRepartija", encodeValue (jsonEncRepartija v1))
                    TipoDistribucionPartes v1 -> ("TipoDistribucionPartes", encodeValue (jsonEncDistribucionPartes v1))
    in encodeSumObjectWithSingleField keyval val



type alias DistribucionPartes  =
   { id: ULID
   , partes: (List Parte)
   }

jsonDecDistribucionPartes : Json.Decode.Decoder ( DistribucionPartes )
jsonDecDistribucionPartes =
   Json.Decode.succeed DistribucionPartes
   |> required "id" (jsonDecULID)
   |> required "partes" (Json.Decode.list (jsonDecParte))

jsonEncDistribucionPartes : DistribucionPartes -> Value
jsonEncDistribucionPartes  val =
   Json.Encode.object
   [ ("id", jsonEncULID val.id)
   , ("partes", (Json.Encode.list jsonEncParte) val.partes)
   ]



type DistribucionDeSobras  =
    SobrasNoDistribuir 
    | SobrasProporcional 

jsonDecDistribucionDeSobras : Json.Decode.Decoder ( DistribucionDeSobras )
jsonDecDistribucionDeSobras = 
    let jsonDecDictDistribucionDeSobras = Dict.fromList [("SobrasNoDistribuir", SobrasNoDistribuir), ("SobrasProporcional", SobrasProporcional)]
    in  decodeSumUnaries "DistribucionDeSobras" jsonDecDictDistribucionDeSobras

jsonEncDistribucionDeSobras : DistribucionDeSobras -> Value
jsonEncDistribucionDeSobras  val =
    case val of
        SobrasNoDistribuir -> Json.Encode.string "SobrasNoDistribuir"
        SobrasProporcional -> Json.Encode.string "SobrasProporcional"



type alias Repartija  =
   { id: ULID
   , nombre: String
   , extra: Monto
   , distribucionDeSobras: DistribucionDeSobras
   , items: (List RepartijaItem)
   , claims: (List RepartijaClaim)
   , noConsumieron: (List ParticipanteId)
   }

jsonDecRepartija : Json.Decode.Decoder ( Repartija )
jsonDecRepartija =
   Json.Decode.succeed Repartija
   |> required "id" (jsonDecULID)
   |> required "nombre" (Json.Decode.string)
   |> required "extra" (jsonDecMonto)
   |> required "distribucionDeSobras" (jsonDecDistribucionDeSobras)
   |> required "items" (Json.Decode.list (jsonDecRepartijaItem))
   |> required "claims" (Json.Decode.list (jsonDecRepartijaClaim))
   |> required "noConsumieron" (Json.Decode.list (jsonDecParticipanteId))

jsonEncRepartija : Repartija -> Value
jsonEncRepartija  val =
   Json.Encode.object
   [ ("id", jsonEncULID val.id)
   , ("nombre", Json.Encode.string val.nombre)
   , ("extra", jsonEncMonto val.extra)
   , ("distribucionDeSobras", jsonEncDistribucionDeSobras val.distribucionDeSobras)
   , ("items", (Json.Encode.list jsonEncRepartijaItem) val.items)
   , ("claims", (Json.Encode.list jsonEncRepartijaClaim) val.claims)
   , ("noConsumieron", (Json.Encode.list jsonEncParticipanteId) val.noConsumieron)
   ]



type alias RepartijaItem  =
   { id: ULID
   , nombre: String
   , monto: Monto
   , cantidad: Int
   }

jsonDecRepartijaItem : Json.Decode.Decoder ( RepartijaItem )
jsonDecRepartijaItem =
   Json.Decode.succeed RepartijaItem
   |> required "id" (jsonDecULID)
   |> required "nombre" (Json.Decode.string)
   |> required "monto" (jsonDecMonto)
   |> required "cantidad" (Json.Decode.int)

jsonEncRepartijaItem : RepartijaItem -> Value
jsonEncRepartijaItem  val =
   Json.Encode.object
   [ ("id", jsonEncULID val.id)
   , ("nombre", Json.Encode.string val.nombre)
   , ("monto", jsonEncMonto val.monto)
   , ("cantidad", Json.Encode.int val.cantidad)
   ]



type alias RepartijaClaim  =
   { id: ULID
   , participante: ParticipanteId
   , itemId: ULID
   , cantidad: (Maybe Int)
   }

jsonDecRepartijaClaim : Json.Decode.Decoder ( RepartijaClaim )
jsonDecRepartijaClaim =
   Json.Decode.succeed RepartijaClaim
   |> required "id" (jsonDecULID)
   |> required "participante" (jsonDecParticipanteId)
   |> required "itemId" (jsonDecULID)
   |> fnullable "cantidad" (Json.Decode.int)

jsonEncRepartijaClaim : RepartijaClaim -> Value
jsonEncRepartijaClaim  val =
   Json.Encode.object
   [ ("id", jsonEncULID val.id)
   , ("participante", jsonEncParticipanteId val.participante)
   , ("itemId", jsonEncULID val.itemId)
   , ("cantidad", (maybeEncode (Json.Encode.int)) val.cantidad)
   ]



type ClaimInvalido  =
    ClaimDeItemAjeno 
    | ClaimConCantidadInvalida 
    | ClaimMezclaFormasDeRepartir 

jsonDecClaimInvalido : Json.Decode.Decoder ( ClaimInvalido )
jsonDecClaimInvalido = 
    let jsonDecDictClaimInvalido = Dict.fromList [("ClaimDeItemAjeno", ClaimDeItemAjeno), ("ClaimConCantidadInvalida", ClaimConCantidadInvalida), ("ClaimMezclaFormasDeRepartir", ClaimMezclaFormasDeRepartir)]
    in  decodeSumUnaries "ClaimInvalido" jsonDecDictClaimInvalido

jsonEncClaimInvalido : ClaimInvalido -> Value
jsonEncClaimInvalido  val =
    case val of
        ClaimDeItemAjeno -> Json.Encode.string "ClaimDeItemAjeno"
        ClaimConCantidadInvalida -> Json.Encode.string "ClaimConCantidadInvalida"
        ClaimMezclaFormasDeRepartir -> Json.Encode.string "ClaimMezclaFormasDeRepartir"



type alias ShallowRepartija  =
   { shallowId: ULID
   , shallowNombre: String
   }

jsonDecShallowRepartija : Json.Decode.Decoder ( ShallowRepartija )
jsonDecShallowRepartija =
   Json.Decode.succeed ShallowRepartija
   |> required "shallowId" (jsonDecULID)
   |> required "shallowNombre" (Json.Decode.string)

jsonEncShallowRepartija : ShallowRepartija -> Value
jsonEncShallowRepartija  val =
   Json.Encode.object
   [ ("shallowId", jsonEncULID val.shallowId)
   , ("shallowNombre", Json.Encode.string val.shallowNombre)
   ]



type alias RepartijaForFrontend  =
   { repartija: Repartija
   , pagoId: ULID
   , pagoNombre: String
   , pagoMoneda: Moneda
   , detalle: DetalleRepartija
   }

jsonDecRepartijaForFrontend : Json.Decode.Decoder ( RepartijaForFrontend )
jsonDecRepartijaForFrontend =
   Json.Decode.succeed RepartijaForFrontend
   |> required "repartija" (jsonDecRepartija)
   |> required "pagoId" (jsonDecULID)
   |> required "pagoNombre" (Json.Decode.string)
   |> required "pagoMoneda" (jsonDecMoneda)
   |> required "detalle" (jsonDecDetalleRepartija)

jsonEncRepartijaForFrontend : RepartijaForFrontend -> Value
jsonEncRepartijaForFrontend  val =
   Json.Encode.object
   [ ("repartija", jsonEncRepartija val.repartija)
   , ("pagoId", jsonEncULID val.pagoId)
   , ("pagoNombre", Json.Encode.string val.pagoNombre)
   , ("pagoMoneda", jsonEncMoneda val.pagoMoneda)
   , ("detalle", jsonEncDetalleRepartija val.detalle)
   ]



type alias DetalleRepartija  =
   { porItem: (List DetalleDeItem)
   , propina: (Netos Monto)
   , sinReclamar: DetalleSinReclamar
   , totales: (Netos Monto)
   }

jsonDecDetalleRepartija : Json.Decode.Decoder ( DetalleRepartija )
jsonDecDetalleRepartija =
   Json.Decode.succeed DetalleRepartija
   |> required "porItem" (Json.Decode.list (jsonDecDetalleDeItem))
   |> required "propina" (jsonDecNetos (jsonDecMonto))
   |> required "sinReclamar" (jsonDecDetalleSinReclamar)
   |> required "totales" (jsonDecNetos (jsonDecMonto))

jsonEncDetalleRepartija : DetalleRepartija -> Value
jsonEncDetalleRepartija  val =
   Json.Encode.object
   [ ("porItem", (Json.Encode.list jsonEncDetalleDeItem) val.porItem)
   , ("propina", (jsonEncNetos (jsonEncMonto)) val.propina)
   , ("sinReclamar", jsonEncDetalleSinReclamar val.sinReclamar)
   , ("totales", (jsonEncNetos (jsonEncMonto)) val.totales)
   ]



type alias DetalleDeItem  =
   { item: RepartijaItem
   , consumos: (Netos Monto)
   , montoSinReclamar: Monto
   , estado: EstadoDeItem
   , resolucion: ResolucionDeItem
   }

jsonDecDetalleDeItem : Json.Decode.Decoder ( DetalleDeItem )
jsonDecDetalleDeItem =
   Json.Decode.succeed DetalleDeItem
   |> required "item" (jsonDecRepartijaItem)
   |> required "consumos" (jsonDecNetos (jsonDecMonto))
   |> required "montoSinReclamar" (jsonDecMonto)
   |> required "estado" (jsonDecEstadoDeItem)
   |> required "resolucion" (jsonDecResolucionDeItem)

jsonEncDetalleDeItem : DetalleDeItem -> Value
jsonEncDetalleDeItem  val =
   Json.Encode.object
   [ ("item", jsonEncRepartijaItem val.item)
   , ("consumos", (jsonEncNetos (jsonEncMonto)) val.consumos)
   , ("montoSinReclamar", jsonEncMonto val.montoSinReclamar)
   , ("estado", jsonEncEstadoDeItem val.estado)
   , ("resolucion", jsonEncResolucionDeItem val.resolucion)
   ]



type EstadoDeItem  =
    EstadoSinReclamar 
    | EstadoRepartidoPorCantidad DiferenciaDeUnidades
    | EstadoRepartidoEquitativamente Int
    | EstadoRepartoIncorrecto 

jsonDecEstadoDeItem : Json.Decode.Decoder ( EstadoDeItem )
jsonDecEstadoDeItem =
    let jsonDecDictEstadoDeItem = Dict.fromList
            [ ("EstadoSinReclamar", Json.Decode.lazy (\_ -> Json.Decode.succeed EstadoSinReclamar))
            , ("EstadoRepartidoPorCantidad", Json.Decode.lazy (\_ -> Json.Decode.map EstadoRepartidoPorCantidad (jsonDecDiferenciaDeUnidades)))
            , ("EstadoRepartidoEquitativamente", Json.Decode.lazy (\_ -> Json.Decode.map EstadoRepartidoEquitativamente (Json.Decode.int)))
            , ("EstadoRepartoIncorrecto", Json.Decode.lazy (\_ -> Json.Decode.succeed EstadoRepartoIncorrecto))
            ]
    in  decodeSumObjectWithSingleField  "EstadoDeItem" jsonDecDictEstadoDeItem

jsonEncEstadoDeItem : EstadoDeItem -> Value
jsonEncEstadoDeItem  val =
    let keyval v = case v of
                    EstadoSinReclamar  -> ("EstadoSinReclamar", encodeValue (Json.Encode.list identity []))
                    EstadoRepartidoPorCantidad v1 -> ("EstadoRepartidoPorCantidad", encodeValue (jsonEncDiferenciaDeUnidades v1))
                    EstadoRepartidoEquitativamente v1 -> ("EstadoRepartidoEquitativamente", encodeValue (Json.Encode.int v1))
                    EstadoRepartoIncorrecto  -> ("EstadoRepartoIncorrecto", encodeValue (Json.Encode.list identity []))
    in encodeSumObjectWithSingleField keyval val



type DiferenciaDeUnidades  =
    UnidadesExactas 
    | FaltanUnidades Int
    | SobranUnidades Int

jsonDecDiferenciaDeUnidades : Json.Decode.Decoder ( DiferenciaDeUnidades )
jsonDecDiferenciaDeUnidades =
    let jsonDecDictDiferenciaDeUnidades = Dict.fromList
            [ ("UnidadesExactas", Json.Decode.lazy (\_ -> Json.Decode.succeed UnidadesExactas))
            , ("FaltanUnidades", Json.Decode.lazy (\_ -> Json.Decode.map FaltanUnidades (Json.Decode.int)))
            , ("SobranUnidades", Json.Decode.lazy (\_ -> Json.Decode.map SobranUnidades (Json.Decode.int)))
            ]
    in  decodeSumObjectWithSingleField  "DiferenciaDeUnidades" jsonDecDictDiferenciaDeUnidades

jsonEncDiferenciaDeUnidades : DiferenciaDeUnidades -> Value
jsonEncDiferenciaDeUnidades  val =
    let keyval v = case v of
                    UnidadesExactas  -> ("UnidadesExactas", encodeValue (Json.Encode.list identity []))
                    FaltanUnidades v1 -> ("FaltanUnidades", encodeValue (Json.Encode.int v1))
                    SobranUnidades v1 -> ("SobranUnidades", encodeValue (Json.Encode.int v1))
    in encodeSumObjectWithSingleField keyval val



type ResolucionDeItem  =
    ItemResuelto 
    | ItemConAdvertencia 
    | ItemNoResuelto 

jsonDecResolucionDeItem : Json.Decode.Decoder ( ResolucionDeItem )
jsonDecResolucionDeItem = 
    let jsonDecDictResolucionDeItem = Dict.fromList [("ItemResuelto", ItemResuelto), ("ItemConAdvertencia", ItemConAdvertencia), ("ItemNoResuelto", ItemNoResuelto)]
    in  decodeSumUnaries "ResolucionDeItem" jsonDecDictResolucionDeItem

jsonEncResolucionDeItem : ResolucionDeItem -> Value
jsonEncResolucionDeItem  val =
    case val of
        ItemResuelto -> Json.Encode.string "ItemResuelto"
        ItemConAdvertencia -> Json.Encode.string "ItemConAdvertencia"
        ItemNoResuelto -> Json.Encode.string "ItemNoResuelto"



type alias DetalleSinReclamar  =
   { cantidadDeItems: Int
   , montoTotal: Monto
   , porParticipante: (Netos Monto)
   }

jsonDecDetalleSinReclamar : Json.Decode.Decoder ( DetalleSinReclamar )
jsonDecDetalleSinReclamar =
   Json.Decode.succeed DetalleSinReclamar
   |> required "cantidadDeItems" (Json.Decode.int)
   |> required "montoTotal" (jsonDecMonto)
   |> required "porParticipante" (jsonDecNetos (jsonDecMonto))

jsonEncDetalleSinReclamar : DetalleSinReclamar -> Value
jsonEncDetalleSinReclamar  val =
   Json.Encode.object
   [ ("cantidadDeItems", Json.Encode.int val.cantidadDeItems)
   , ("montoTotal", jsonEncMonto val.montoTotal)
   , ("porParticipante", (jsonEncNetos (jsonEncMonto)) val.porParticipante)
   ]



type AccionDeRepartija  =
    AgregarUnidades ULID Int
    | QuitarUnidades ULID Int
    | SepararUnidades ULID Int String
    | RepartirProporcionalmente ULID
    | AgregarItem String Monto Int
    | UnirItems ULID ULID String

jsonDecAccionDeRepartija : Json.Decode.Decoder ( AccionDeRepartija )
jsonDecAccionDeRepartija =
    let jsonDecDictAccionDeRepartija = Dict.fromList
            [ ("AgregarUnidades", Json.Decode.lazy (\_ -> Json.Decode.map2 AgregarUnidades (Json.Decode.index 0 (jsonDecULID)) (Json.Decode.index 1 (Json.Decode.int))))
            , ("QuitarUnidades", Json.Decode.lazy (\_ -> Json.Decode.map2 QuitarUnidades (Json.Decode.index 0 (jsonDecULID)) (Json.Decode.index 1 (Json.Decode.int))))
            , ("SepararUnidades", Json.Decode.lazy (\_ -> Json.Decode.map3 SepararUnidades (Json.Decode.index 0 (jsonDecULID)) (Json.Decode.index 1 (Json.Decode.int)) (Json.Decode.index 2 (Json.Decode.string))))
            , ("RepartirProporcionalmente", Json.Decode.lazy (\_ -> Json.Decode.map RepartirProporcionalmente (jsonDecULID)))
            , ("AgregarItem", Json.Decode.lazy (\_ -> Json.Decode.map3 AgregarItem (Json.Decode.index 0 (Json.Decode.string)) (Json.Decode.index 1 (jsonDecMonto)) (Json.Decode.index 2 (Json.Decode.int))))
            , ("UnirItems", Json.Decode.lazy (\_ -> Json.Decode.map3 UnirItems (Json.Decode.index 0 (jsonDecULID)) (Json.Decode.index 1 (jsonDecULID)) (Json.Decode.index 2 (Json.Decode.string))))
            ]
    in  decodeSumObjectWithSingleField  "AccionDeRepartija" jsonDecDictAccionDeRepartija

jsonEncAccionDeRepartija : AccionDeRepartija -> Value
jsonEncAccionDeRepartija  val =
    let keyval v = case v of
                    AgregarUnidades v1 v2 -> ("AgregarUnidades", encodeValue (Json.Encode.list identity [jsonEncULID v1, Json.Encode.int v2]))
                    QuitarUnidades v1 v2 -> ("QuitarUnidades", encodeValue (Json.Encode.list identity [jsonEncULID v1, Json.Encode.int v2]))
                    SepararUnidades v1 v2 v3 -> ("SepararUnidades", encodeValue (Json.Encode.list identity [jsonEncULID v1, Json.Encode.int v2, Json.Encode.string v3]))
                    RepartirProporcionalmente v1 -> ("RepartirProporcionalmente", encodeValue (jsonEncULID v1))
                    AgregarItem v1 v2 v3 -> ("AgregarItem", encodeValue (Json.Encode.list identity [Json.Encode.string v1, jsonEncMonto v2, Json.Encode.int v3]))
                    UnirItems v1 v2 v3 -> ("UnirItems", encodeValue (Json.Encode.list identity [jsonEncULID v1, jsonEncULID v2, Json.Encode.string v3]))
    in encodeSumObjectWithSingleField keyval val



type AccionDeRepartijaInvalida  =
    ItemNoEncontrado 
    | ItemSinUnidades 
    | CantidadDeUnidadesInvalida 
    | NoPuedeQuedarSinItems 
    | UnirConElMismoItem 
    | ItemSinNombre 

jsonDecAccionDeRepartijaInvalida : Json.Decode.Decoder ( AccionDeRepartijaInvalida )
jsonDecAccionDeRepartijaInvalida = 
    let jsonDecDictAccionDeRepartijaInvalida = Dict.fromList [("ItemNoEncontrado", ItemNoEncontrado), ("ItemSinUnidades", ItemSinUnidades), ("CantidadDeUnidadesInvalida", CantidadDeUnidadesInvalida), ("NoPuedeQuedarSinItems", NoPuedeQuedarSinItems), ("UnirConElMismoItem", UnirConElMismoItem), ("ItemSinNombre", ItemSinNombre)]
    in  decodeSumUnaries "AccionDeRepartijaInvalida" jsonDecDictAccionDeRepartijaInvalida

jsonEncAccionDeRepartijaInvalida : AccionDeRepartijaInvalida -> Value
jsonEncAccionDeRepartijaInvalida  val =
    case val of
        ItemNoEncontrado -> Json.Encode.string "ItemNoEncontrado"
        ItemSinUnidades -> Json.Encode.string "ItemSinUnidades"
        CantidadDeUnidadesInvalida -> Json.Encode.string "CantidadDeUnidadesInvalida"
        NoPuedeQuedarSinItems -> Json.Encode.string "NoPuedeQuedarSinItems"
        UnirConElMismoItem -> Json.Encode.string "UnirConElMismoItem"
        ItemSinNombre -> Json.Encode.string "ItemSinNombre"



type ResultadoAccionDeRepartija  =
    AccionDeRepartijaAceptada RepartijaForFrontend
    | AccionDeRepartijaRechazada AccionDeRepartijaInvalida

jsonDecResultadoAccionDeRepartija : Json.Decode.Decoder ( ResultadoAccionDeRepartija )
jsonDecResultadoAccionDeRepartija =
    let jsonDecDictResultadoAccionDeRepartija = Dict.fromList
            [ ("AccionDeRepartijaAceptada", Json.Decode.lazy (\_ -> Json.Decode.map AccionDeRepartijaAceptada (jsonDecRepartijaForFrontend)))
            , ("AccionDeRepartijaRechazada", Json.Decode.lazy (\_ -> Json.Decode.map AccionDeRepartijaRechazada (jsonDecAccionDeRepartijaInvalida)))
            ]
    in  decodeSumObjectWithSingleField  "ResultadoAccionDeRepartija" jsonDecDictResultadoAccionDeRepartija

jsonEncResultadoAccionDeRepartija : ResultadoAccionDeRepartija -> Value
jsonEncResultadoAccionDeRepartija  val =
    let keyval v = case v of
                    AccionDeRepartijaAceptada v1 -> ("AccionDeRepartijaAceptada", encodeValue (jsonEncRepartijaForFrontend v1))
                    AccionDeRepartijaRechazada v1 -> ("AccionDeRepartijaRechazada", encodeValue (jsonEncAccionDeRepartijaInvalida v1))
    in encodeSumObjectWithSingleField keyval val



type ResultadoClaim  =
    ClaimAceptado RepartijaForFrontend
    | ClaimRechazado ClaimInvalido RepartijaForFrontend

jsonDecResultadoClaim : Json.Decode.Decoder ( ResultadoClaim )
jsonDecResultadoClaim =
    let jsonDecDictResultadoClaim = Dict.fromList
            [ ("ClaimAceptado", Json.Decode.lazy (\_ -> Json.Decode.map ClaimAceptado (jsonDecRepartijaForFrontend)))
            , ("ClaimRechazado", Json.Decode.lazy (\_ -> Json.Decode.map2 ClaimRechazado (Json.Decode.index 0 (jsonDecClaimInvalido)) (Json.Decode.index 1 (jsonDecRepartijaForFrontend))))
            ]
    in  decodeSumObjectWithSingleField  "ResultadoClaim" jsonDecDictResultadoClaim

jsonEncResultadoClaim : ResultadoClaim -> Value
jsonEncResultadoClaim  val =
    let keyval v = case v of
                    ClaimAceptado v1 -> ("ClaimAceptado", encodeValue (jsonEncRepartijaForFrontend v1))
                    ClaimRechazado v1 v2 -> ("ClaimRechazado", encodeValue (Json.Encode.list identity [jsonEncClaimInvalido v1, jsonEncRepartijaForFrontend v2]))
    in encodeSumObjectWithSingleField keyval val



type alias PedidoDePreviewDeAccion  =
   { repartija: Repartija
   , accion: AccionDeRepartija
   }

jsonDecPedidoDePreviewDeAccion : Json.Decode.Decoder ( PedidoDePreviewDeAccion )
jsonDecPedidoDePreviewDeAccion =
   Json.Decode.succeed PedidoDePreviewDeAccion
   |> required "repartija" (jsonDecRepartija)
   |> required "accion" (jsonDecAccionDeRepartija)

jsonEncPedidoDePreviewDeAccion : PedidoDePreviewDeAccion -> Value
jsonEncPedidoDePreviewDeAccion  val =
   Json.Encode.object
   [ ("repartija", jsonEncRepartija val.repartija)
   , ("accion", jsonEncAccionDeRepartija val.accion)
   ]



type alias PreviewDeAccion  =
   { repartija: Repartija
   , detalle: DetalleRepartija
   }

jsonDecPreviewDeAccion : Json.Decode.Decoder ( PreviewDeAccion )
jsonDecPreviewDeAccion =
   Json.Decode.succeed PreviewDeAccion
   |> required "repartija" (jsonDecRepartija)
   |> required "detalle" (jsonDecDetalleRepartija)

jsonEncPreviewDeAccion : PreviewDeAccion -> Value
jsonEncPreviewDeAccion  val =
   Json.Encode.object
   [ ("repartija", jsonEncRepartija val.repartija)
   , ("detalle", jsonEncDetalleRepartija val.detalle)
   ]



type ResultadoPreviewDeAccion  =
    PreviewDeAccionAceptada PreviewDeAccion
    | PreviewDeAccionRechazada AccionDeRepartijaInvalida

jsonDecResultadoPreviewDeAccion : Json.Decode.Decoder ( ResultadoPreviewDeAccion )
jsonDecResultadoPreviewDeAccion =
    let jsonDecDictResultadoPreviewDeAccion = Dict.fromList
            [ ("PreviewDeAccionAceptada", Json.Decode.lazy (\_ -> Json.Decode.map PreviewDeAccionAceptada (jsonDecPreviewDeAccion)))
            , ("PreviewDeAccionRechazada", Json.Decode.lazy (\_ -> Json.Decode.map PreviewDeAccionRechazada (jsonDecAccionDeRepartijaInvalida)))
            ]
    in  decodeSumObjectWithSingleField  "ResultadoPreviewDeAccion" jsonDecDictResultadoPreviewDeAccion

jsonEncResultadoPreviewDeAccion : ResultadoPreviewDeAccion -> Value
jsonEncResultadoPreviewDeAccion  val =
    let keyval v = case v of
                    PreviewDeAccionAceptada v1 -> ("PreviewDeAccionAceptada", encodeValue (jsonEncPreviewDeAccion v1))
                    PreviewDeAccionRechazada v1 -> ("PreviewDeAccionRechazada", encodeValue (jsonEncAccionDeRepartijaInvalida v1))
    in encodeSumObjectWithSingleField keyval val



type Premio  =
    Mecenas {porcentaje: Int}
    | Gloton {porcentaje: Int}
    | Rayo {minutos: Int}
    | Infaltable {gastos: Int, total: Int}
    | PagadorSerial {gastos: Int}
    | GranGasto {gasto: String, porcentaje: Int}
    | Equilibrista {porcentaje: Int}
    | Pedidor {items: Int}
    | Gourmet {item: String}
    | Abstemio {veces: Int}
    | Fundador {fecha: Day}
    | BienAcompanado {porcentaje: Int}
    | LoboSolitario {porcentaje: Int}
    | DuplaInseparable {gastos: Int}
    | VueltaTriunfal {diasDeSilencio: Int}
    | Administrador {cargas: Int}
    | Noctambulo {cargas: Int}

jsonDecPremio : Json.Decode.Decoder ( Premio )
jsonDecPremio =
    let jsonDecDictPremio = Dict.fromList
            [ ("Mecenas", Json.Decode.lazy (\_ -> Json.Decode.map Mecenas (   Json.Decode.succeed (\pporcentaje -> { porcentaje = pporcentaje })    |> required "porcentaje" (Json.Decode.int))))
            , ("Gloton", Json.Decode.lazy (\_ -> Json.Decode.map Gloton (   Json.Decode.succeed (\pporcentaje -> { porcentaje = pporcentaje })    |> required "porcentaje" (Json.Decode.int))))
            , ("Rayo", Json.Decode.lazy (\_ -> Json.Decode.map Rayo (   Json.Decode.succeed (\pminutos -> { minutos = pminutos })    |> required "minutos" (Json.Decode.int))))
            , ("Infaltable", Json.Decode.lazy (\_ -> Json.Decode.map Infaltable (   Json.Decode.succeed (\pgastos ptotal -> { gastos = pgastos, total = ptotal })    |> required "gastos" (Json.Decode.int)    |> required "total" (Json.Decode.int))))
            , ("PagadorSerial", Json.Decode.lazy (\_ -> Json.Decode.map PagadorSerial (   Json.Decode.succeed (\pgastos -> { gastos = pgastos })    |> required "gastos" (Json.Decode.int))))
            , ("GranGasto", Json.Decode.lazy (\_ -> Json.Decode.map GranGasto (   Json.Decode.succeed (\pgasto pporcentaje -> { gasto = pgasto, porcentaje = pporcentaje })    |> required "gasto" (Json.Decode.string)    |> required "porcentaje" (Json.Decode.int))))
            , ("Equilibrista", Json.Decode.lazy (\_ -> Json.Decode.map Equilibrista (   Json.Decode.succeed (\pporcentaje -> { porcentaje = pporcentaje })    |> required "porcentaje" (Json.Decode.int))))
            , ("Pedidor", Json.Decode.lazy (\_ -> Json.Decode.map Pedidor (   Json.Decode.succeed (\pitems -> { items = pitems })    |> required "items" (Json.Decode.int))))
            , ("Gourmet", Json.Decode.lazy (\_ -> Json.Decode.map Gourmet (   Json.Decode.succeed (\pitem -> { item = pitem })    |> required "item" (Json.Decode.string))))
            , ("Abstemio", Json.Decode.lazy (\_ -> Json.Decode.map Abstemio (   Json.Decode.succeed (\pveces -> { veces = pveces })    |> required "veces" (Json.Decode.int))))
            , ("Fundador", Json.Decode.lazy (\_ -> Json.Decode.map Fundador (   Json.Decode.succeed (\pfecha -> { fecha = pfecha })    |> required "fecha" (jsonDecDay))))
            , ("BienAcompanado", Json.Decode.lazy (\_ -> Json.Decode.map BienAcompanado (   Json.Decode.succeed (\pporcentaje -> { porcentaje = pporcentaje })    |> required "porcentaje" (Json.Decode.int))))
            , ("LoboSolitario", Json.Decode.lazy (\_ -> Json.Decode.map LoboSolitario (   Json.Decode.succeed (\pporcentaje -> { porcentaje = pporcentaje })    |> required "porcentaje" (Json.Decode.int))))
            , ("DuplaInseparable", Json.Decode.lazy (\_ -> Json.Decode.map DuplaInseparable (   Json.Decode.succeed (\pgastos -> { gastos = pgastos })    |> required "gastos" (Json.Decode.int))))
            , ("VueltaTriunfal", Json.Decode.lazy (\_ -> Json.Decode.map VueltaTriunfal (   Json.Decode.succeed (\pdiasDeSilencio -> { diasDeSilencio = pdiasDeSilencio })    |> required "diasDeSilencio" (Json.Decode.int))))
            , ("Administrador", Json.Decode.lazy (\_ -> Json.Decode.map Administrador (   Json.Decode.succeed (\pcargas -> { cargas = pcargas })    |> required "cargas" (Json.Decode.int))))
            , ("Noctambulo", Json.Decode.lazy (\_ -> Json.Decode.map Noctambulo (   Json.Decode.succeed (\pcargas -> { cargas = pcargas })    |> required "cargas" (Json.Decode.int))))
            ]
    in  decodeSumObjectWithSingleField  "Premio" jsonDecDictPremio

jsonEncPremio : Premio -> Value
jsonEncPremio  val =
    let keyval v = case v of
                    Mecenas vs -> ("Mecenas", encodeObject [("porcentaje", Json.Encode.int vs.porcentaje)])
                    Gloton vs -> ("Gloton", encodeObject [("porcentaje", Json.Encode.int vs.porcentaje)])
                    Rayo vs -> ("Rayo", encodeObject [("minutos", Json.Encode.int vs.minutos)])
                    Infaltable vs -> ("Infaltable", encodeObject [("gastos", Json.Encode.int vs.gastos), ("total", Json.Encode.int vs.total)])
                    PagadorSerial vs -> ("PagadorSerial", encodeObject [("gastos", Json.Encode.int vs.gastos)])
                    GranGasto vs -> ("GranGasto", encodeObject [("gasto", Json.Encode.string vs.gasto), ("porcentaje", Json.Encode.int vs.porcentaje)])
                    Equilibrista vs -> ("Equilibrista", encodeObject [("porcentaje", Json.Encode.int vs.porcentaje)])
                    Pedidor vs -> ("Pedidor", encodeObject [("items", Json.Encode.int vs.items)])
                    Gourmet vs -> ("Gourmet", encodeObject [("item", Json.Encode.string vs.item)])
                    Abstemio vs -> ("Abstemio", encodeObject [("veces", Json.Encode.int vs.veces)])
                    Fundador vs -> ("Fundador", encodeObject [("fecha", jsonEncDay vs.fecha)])
                    BienAcompanado vs -> ("BienAcompanado", encodeObject [("porcentaje", Json.Encode.int vs.porcentaje)])
                    LoboSolitario vs -> ("LoboSolitario", encodeObject [("porcentaje", Json.Encode.int vs.porcentaje)])
                    DuplaInseparable vs -> ("DuplaInseparable", encodeObject [("gastos", Json.Encode.int vs.gastos)])
                    VueltaTriunfal vs -> ("VueltaTriunfal", encodeObject [("diasDeSilencio", Json.Encode.int vs.diasDeSilencio)])
                    Administrador vs -> ("Administrador", encodeObject [("cargas", Json.Encode.int vs.cargas)])
                    Noctambulo vs -> ("Noctambulo", encodeObject [("cargas", Json.Encode.int vs.cargas)])
    in encodeSumObjectWithSingleField keyval val



type Lamina  =
    LaminaDuracion {desde: Day, hasta: Day, dias: Int}
    | LaminaGastos {cantidad: Int, diasDistintos: Int}
    | LaminaMesMasMovido {anio: Int, mes: Int, cantidad: Int}
    | LaminaGranDia {dia: Day, cantidad: Int, porcentajeDelTotal: Int}
    | LaminaParticipantes {cantidad: Int, conCuenta: Int}
    | LaminaRachaDeMeses {meses: Int}
    | LaminaMonedas {monedas: (List Moneda)}
    | LaminaRepartijas {tickets: Int, items: Int}
    | LaminaTransferenciasSaldadas {cantidad: Int}
    | LaminaPremio {premio: Premio, ganadores: (List ParticipanteId)}
    | LaminaTodosIguales {participantes: Int}
    | LaminaASaldar {pendientes: Int}

jsonDecLamina : Json.Decode.Decoder ( Lamina )
jsonDecLamina =
    let jsonDecDictLamina = Dict.fromList
            [ ("LaminaDuracion", Json.Decode.lazy (\_ -> Json.Decode.map LaminaDuracion (   Json.Decode.succeed (\pdesde phasta pdias -> { desde = pdesde, hasta = phasta, dias = pdias })    |> required "desde" (jsonDecDay)    |> required "hasta" (jsonDecDay)    |> required "dias" (Json.Decode.int))))
            , ("LaminaGastos", Json.Decode.lazy (\_ -> Json.Decode.map LaminaGastos (   Json.Decode.succeed (\pcantidad pdiasDistintos -> { cantidad = pcantidad, diasDistintos = pdiasDistintos })    |> required "cantidad" (Json.Decode.int)    |> required "diasDistintos" (Json.Decode.int))))
            , ("LaminaMesMasMovido", Json.Decode.lazy (\_ -> Json.Decode.map LaminaMesMasMovido (   Json.Decode.succeed (\panio pmes pcantidad -> { anio = panio, mes = pmes, cantidad = pcantidad })    |> required "anio" (Json.Decode.int)    |> required "mes" (Json.Decode.int)    |> required "cantidad" (Json.Decode.int))))
            , ("LaminaGranDia", Json.Decode.lazy (\_ -> Json.Decode.map LaminaGranDia (   Json.Decode.succeed (\pdia pcantidad pporcentajeDelTotal -> { dia = pdia, cantidad = pcantidad, porcentajeDelTotal = pporcentajeDelTotal })    |> required "dia" (jsonDecDay)    |> required "cantidad" (Json.Decode.int)    |> required "porcentajeDelTotal" (Json.Decode.int))))
            , ("LaminaParticipantes", Json.Decode.lazy (\_ -> Json.Decode.map LaminaParticipantes (   Json.Decode.succeed (\pcantidad pconCuenta -> { cantidad = pcantidad, conCuenta = pconCuenta })    |> required "cantidad" (Json.Decode.int)    |> required "conCuenta" (Json.Decode.int))))
            , ("LaminaRachaDeMeses", Json.Decode.lazy (\_ -> Json.Decode.map LaminaRachaDeMeses (   Json.Decode.succeed (\pmeses -> { meses = pmeses })    |> required "meses" (Json.Decode.int))))
            , ("LaminaMonedas", Json.Decode.lazy (\_ -> Json.Decode.map LaminaMonedas (   Json.Decode.succeed (\pmonedas -> { monedas = pmonedas })    |> required "monedas" (Json.Decode.list (jsonDecMoneda)))))
            , ("LaminaRepartijas", Json.Decode.lazy (\_ -> Json.Decode.map LaminaRepartijas (   Json.Decode.succeed (\ptickets pitems -> { tickets = ptickets, items = pitems })    |> required "tickets" (Json.Decode.int)    |> required "items" (Json.Decode.int))))
            , ("LaminaTransferenciasSaldadas", Json.Decode.lazy (\_ -> Json.Decode.map LaminaTransferenciasSaldadas (   Json.Decode.succeed (\pcantidad -> { cantidad = pcantidad })    |> required "cantidad" (Json.Decode.int))))
            , ("LaminaPremio", Json.Decode.lazy (\_ -> Json.Decode.map LaminaPremio (   Json.Decode.succeed (\ppremio pganadores -> { premio = ppremio, ganadores = pganadores })    |> required "premio" (jsonDecPremio)    |> required "ganadores" (Json.Decode.list (jsonDecParticipanteId)))))
            , ("LaminaTodosIguales", Json.Decode.lazy (\_ -> Json.Decode.map LaminaTodosIguales (   Json.Decode.succeed (\pparticipantes -> { participantes = pparticipantes })    |> required "participantes" (Json.Decode.int))))
            , ("LaminaASaldar", Json.Decode.lazy (\_ -> Json.Decode.map LaminaASaldar (   Json.Decode.succeed (\ppendientes -> { pendientes = ppendientes })    |> required "pendientes" (Json.Decode.int))))
            ]
    in  decodeSumObjectWithSingleField  "Lamina" jsonDecDictLamina

jsonEncLamina : Lamina -> Value
jsonEncLamina  val =
    let keyval v = case v of
                    LaminaDuracion vs -> ("LaminaDuracion", encodeObject [("desde", jsonEncDay vs.desde), ("hasta", jsonEncDay vs.hasta), ("dias", Json.Encode.int vs.dias)])
                    LaminaGastos vs -> ("LaminaGastos", encodeObject [("cantidad", Json.Encode.int vs.cantidad), ("diasDistintos", Json.Encode.int vs.diasDistintos)])
                    LaminaMesMasMovido vs -> ("LaminaMesMasMovido", encodeObject [("anio", Json.Encode.int vs.anio), ("mes", Json.Encode.int vs.mes), ("cantidad", Json.Encode.int vs.cantidad)])
                    LaminaGranDia vs -> ("LaminaGranDia", encodeObject [("dia", jsonEncDay vs.dia), ("cantidad", Json.Encode.int vs.cantidad), ("porcentajeDelTotal", Json.Encode.int vs.porcentajeDelTotal)])
                    LaminaParticipantes vs -> ("LaminaParticipantes", encodeObject [("cantidad", Json.Encode.int vs.cantidad), ("conCuenta", Json.Encode.int vs.conCuenta)])
                    LaminaRachaDeMeses vs -> ("LaminaRachaDeMeses", encodeObject [("meses", Json.Encode.int vs.meses)])
                    LaminaMonedas vs -> ("LaminaMonedas", encodeObject [("monedas", (Json.Encode.list jsonEncMoneda) vs.monedas)])
                    LaminaRepartijas vs -> ("LaminaRepartijas", encodeObject [("tickets", Json.Encode.int vs.tickets), ("items", Json.Encode.int vs.items)])
                    LaminaTransferenciasSaldadas vs -> ("LaminaTransferenciasSaldadas", encodeObject [("cantidad", Json.Encode.int vs.cantidad)])
                    LaminaPremio vs -> ("LaminaPremio", encodeObject [("premio", jsonEncPremio vs.premio), ("ganadores", (Json.Encode.list jsonEncParticipanteId) vs.ganadores)])
                    LaminaTodosIguales vs -> ("LaminaTodosIguales", encodeObject [("participantes", Json.Encode.int vs.participantes)])
                    LaminaASaldar vs -> ("LaminaASaldar", encodeObject [("pendientes", Json.Encode.int vs.pendientes)])
    in encodeSumObjectWithSingleField keyval val


postGrupo : CreateGrupoParams -> (Result Http.Error  (Grupo)  -> msg) -> Cmd msg
postGrupo body toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "POST"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    ]
                    params
            , body =
                Http.jsonBody (jsonEncCreateGrupoParams body)
            , expect =
                Http.expectJson toMsg jsonDecGrupo
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

postMeGrupos : CreateGrupoAsUserParams -> (Result Http.Error  (Grupo)  -> msg) -> Cmd msg
postMeGrupos body toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "POST"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "me"
                    , "grupos"
                    ]
                    params
            , body =
                Http.jsonBody (jsonEncCreateGrupoAsUserParams body)
            , expect =
                Http.expectJson toMsg jsonDecGrupo
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

getGrupoById : ULID -> (Result Http.Error  (Grupo)  -> msg) -> Cmd msg
getGrupoById capture_id toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "GET"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg jsonDecGrupo
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

getGruposNombres : (List ULID) -> (Result Http.Error  ((List GrupoConNombre))  -> msg) -> Cmd msg
getGruposNombres query_id toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [ query_id
                    |> List.map (Url.Builder.string "id[]"
                                 >> Just)
                ])
    in
        Http.request
            { method =
                "GET"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupos"
                    , "nombres"
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg (Json.Decode.list (jsonDecGrupoConNombre))
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

getGrupoByIdResumen : ULID -> (Result Http.Error  (ResumenGrupo)  -> msg) -> Cmd msg
getGrupoByIdResumen capture_id toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "GET"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "resumen"
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg jsonDecResumenGrupo
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

getGrupoByIdRetrospectiva : ULID -> (Result Http.Error  ((List Lamina))  -> msg) -> Cmd msg
getGrupoByIdRetrospectiva capture_id toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "GET"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "retrospectiva"
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg (Json.Decode.list (jsonDecLamina))
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

getGrupoByIdEventos : ULID -> (Maybe ULID) -> (Result Http.Error  (PaginaDeEventos)  -> msg) -> Cmd msg
getGrupoByIdEventos capture_id query_antesDe toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [ [ query_antesDe
                    |> Maybe.map (Url.Builder.string "antesDe") ]
                ])
    in
        Http.request
            { method =
                "GET"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "eventos"
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg jsonDecPaginaDeEventos
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

getGrupoByIdParticipantesByParticipanteIdNovedades : ULID -> ULID -> (Result Http.Error  (Novedades)  -> msg) -> Cmd msg
getGrupoByIdParticipantesByParticipanteIdNovedades capture_id capture_participanteId toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "GET"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "participantes"
                    , (capture_participanteId)
                    , "novedades"
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg jsonDecNovedades
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

putGrupoByIdParticipantesByParticipanteIdVisto : ULID -> ULID -> ULID -> (Result Http.Error  (Novedades)  -> msg) -> Cmd msg
putGrupoByIdParticipantesByParticipanteIdVisto capture_id capture_participanteId body toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "PUT"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "participantes"
                    , (capture_participanteId)
                    , "visto"
                    ]
                    params
            , body =
                Http.jsonBody (jsonEncULID body)
            , expect =
                Http.expectJson toMsg jsonDecNovedades
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

putGrupoById : (Maybe ULID) -> ULID -> UpdateGrupoParams -> (Result Http.Error  (Grupo)  -> msg) -> Cmd msg
putGrupoById header_X_Participante capture_id body toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "PUT"
            , headers =
                List.filterMap identity
                    [ Maybe.map (Http.header "X-Participante") header_X_Participante
                    ]
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    ]
                    params
            , body =
                Http.jsonBody (jsonEncUpdateGrupoParams body)
            , expect =
                Http.expectJson toMsg jsonDecGrupo
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

postGrupoByIdParticipantes : (Maybe ULID) -> ULID -> ParticipanteAddParams -> (Result Http.Error  (Participante)  -> msg) -> Cmd msg
postGrupoByIdParticipantes header_X_Participante capture_id body toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "POST"
            , headers =
                List.filterMap identity
                    [ Maybe.map (Http.header "X-Participante") header_X_Participante
                    ]
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "participantes"
                    ]
                    params
            , body =
                Http.jsonBody (jsonEncParticipanteAddParams body)
            , expect =
                Http.expectJson toMsg jsonDecParticipante
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

putGrupoByIdParticipantesByParticipanteId : (Maybe ULID) -> ULID -> ULID -> ParticipanteUpdateParams -> (Result Http.Error  (Participante)  -> msg) -> Cmd msg
putGrupoByIdParticipantesByParticipanteId header_X_Participante capture_id capture_participanteId body toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "PUT"
            , headers =
                List.filterMap identity
                    [ Maybe.map (Http.header "X-Participante") header_X_Participante
                    ]
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "participantes"
                    , (capture_participanteId)
                    ]
                    params
            , body =
                Http.jsonBody (jsonEncParticipanteUpdateParams body)
            , expect =
                Http.expectJson toMsg jsonDecParticipante
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

postGrupoByIdPagos : (Maybe ULID) -> ULID -> Pago -> (Result Http.Error  (Pago)  -> msg) -> Cmd msg
postGrupoByIdPagos header_X_Participante capture_id body toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "POST"
            , headers =
                List.filterMap identity
                    [ Maybe.map (Http.header "X-Participante") header_X_Participante
                    ]
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "pagos"
                    ]
                    params
            , body =
                Http.jsonBody (jsonEncPago body)
            , expect =
                Http.expectJson toMsg jsonDecPago
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

getGrupoByIdPagos : ULID -> (Result Http.Error  ((List ShallowPago))  -> msg) -> Cmd msg
getGrupoByIdPagos capture_id toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "GET"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "pagos"
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg (Json.Decode.list (jsonDecShallowPago))
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

getGrupoByIdParticipantesByParticipanteIdPagadoyconsumido : ULID -> ULID -> (Result Http.Error  ((List PagadoYConsumido))  -> msg) -> Cmd msg
getGrupoByIdParticipantesByParticipanteIdPagadoyconsumido capture_id capture_participanteId toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "GET"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "participantes"
                    , (capture_participanteId)
                    , "pagado-y-consumido"
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg (Json.Decode.list (jsonDecPagadoYConsumido))
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

getGrupoByIdPagosByPagoId : ULID -> ULID -> (Result Http.Error  (Pago)  -> msg) -> Cmd msg
getGrupoByIdPagosByPagoId capture_id capture_pagoId toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "GET"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "pagos"
                    , (capture_pagoId)
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg jsonDecPago
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

postPagosResumen : Pago -> (Result Http.Error  (ResumenPago)  -> msg) -> Cmd msg
postPagosResumen body toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "POST"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "pagos"
                    , "resumen"
                    ]
                    params
            , body =
                Http.jsonBody (jsonEncPago body)
            , expect =
                Http.expectJson toMsg jsonDecResumenPago
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

deleteGrupoByIdParticipantesByParticipanteId : (Maybe ULID) -> ULID -> ULID -> (Result Http.Error  (DeleteParticipanteResult)  -> msg) -> Cmd msg
deleteGrupoByIdParticipantesByParticipanteId header_X_Participante capture_id capture_participanteId toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "DELETE"
            , headers =
                List.filterMap identity
                    [ Maybe.map (Http.header "X-Participante") header_X_Participante
                    ]
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "participantes"
                    , (capture_participanteId)
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg jsonDecDeleteParticipanteResult
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

deleteGrupoByIdPagosByPagoId : (Maybe ULID) -> ULID -> ULID -> (Result Http.Error  (ULID)  -> msg) -> Cmd msg
deleteGrupoByIdPagosByPagoId header_X_Participante capture_id capture_pagoId toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "DELETE"
            , headers =
                List.filterMap identity
                    [ Maybe.map (Http.header "X-Participante") header_X_Participante
                    ]
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "pagos"
                    , (capture_pagoId)
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg jsonDecULID
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

putGrupoByIdPagosByPagoId : (Maybe ULID) -> ULID -> ULID -> Pago -> (Result Http.Error  (Pago)  -> msg) -> Cmd msg
putGrupoByIdPagosByPagoId header_X_Participante capture_id capture_pagoId body toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "PUT"
            , headers =
                List.filterMap identity
                    [ Maybe.map (Http.header "X-Participante") header_X_Participante
                    ]
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "pagos"
                    , (capture_pagoId)
                    ]
                    params
            , body =
                Http.jsonBody (jsonEncPago body)
            , expect =
                Http.expectJson toMsg jsonDecPago
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

getRepartijasByRepartijaId : ULID -> (Result Http.Error  (RepartijaForFrontend)  -> msg) -> Cmd msg
getRepartijasByRepartijaId capture_repartijaId toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "GET"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "repartijas"
                    , (capture_repartijaId)
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg jsonDecRepartijaForFrontend
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

putRepartijasByRepartijaIdClaims : (Maybe ULID) -> ULID -> RepartijaClaim -> (Result Http.Error  (ResultadoClaim)  -> msg) -> Cmd msg
putRepartijasByRepartijaIdClaims header_X_Participante capture_repartijaId body toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "PUT"
            , headers =
                List.filterMap identity
                    [ Maybe.map (Http.header "X-Participante") header_X_Participante
                    ]
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "repartijas"
                    , (capture_repartijaId)
                    , "claims"
                    ]
                    params
            , body =
                Http.jsonBody (jsonEncRepartijaClaim body)
            , expect =
                Http.expectJson toMsg jsonDecResultadoClaim
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

deleteRepartijasClaimsByClaimId : (Maybe ULID) -> ULID -> (Result Http.Error  (RepartijaForFrontend)  -> msg) -> Cmd msg
deleteRepartijasClaimsByClaimId header_X_Participante capture_claimId toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "DELETE"
            , headers =
                List.filterMap identity
                    [ Maybe.map (Http.header "X-Participante") header_X_Participante
                    ]
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "repartijas"
                    , "claims"
                    , (capture_claimId)
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg jsonDecRepartijaForFrontend
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

putRepartijasByRepartijaIdNoconsumieronByParticipanteId : (Maybe ULID) -> ULID -> ULID -> (Result Http.Error  (RepartijaForFrontend)  -> msg) -> Cmd msg
putRepartijasByRepartijaIdNoconsumieronByParticipanteId header_X_Participante capture_repartijaId capture_participanteId toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "PUT"
            , headers =
                List.filterMap identity
                    [ Maybe.map (Http.header "X-Participante") header_X_Participante
                    ]
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "repartijas"
                    , (capture_repartijaId)
                    , "no-consumieron"
                    , (capture_participanteId)
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg jsonDecRepartijaForFrontend
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

deleteRepartijasByRepartijaIdNoconsumieronByParticipanteId : (Maybe ULID) -> ULID -> ULID -> (Result Http.Error  (RepartijaForFrontend)  -> msg) -> Cmd msg
deleteRepartijasByRepartijaIdNoconsumieronByParticipanteId header_X_Participante capture_repartijaId capture_participanteId toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "DELETE"
            , headers =
                List.filterMap identity
                    [ Maybe.map (Http.header "X-Participante") header_X_Participante
                    ]
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "repartijas"
                    , (capture_repartijaId)
                    , "no-consumieron"
                    , (capture_participanteId)
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg jsonDecRepartijaForFrontend
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

postRepartijasAccionesPreview : PedidoDePreviewDeAccion -> (Result Http.Error  (ResultadoPreviewDeAccion)  -> msg) -> Cmd msg
postRepartijasAccionesPreview body toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "POST"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "repartijas"
                    , "acciones"
                    , "preview"
                    ]
                    params
            , body =
                Http.jsonBody (jsonEncPedidoDePreviewDeAccion body)
            , expect =
                Http.expectJson toMsg jsonDecResultadoPreviewDeAccion
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

postRepartijasByRepartijaIdAcciones : (Maybe ULID) -> ULID -> AccionDeRepartija -> (Result Http.Error  (ResultadoAccionDeRepartija)  -> msg) -> Cmd msg
postRepartijasByRepartijaIdAcciones header_X_Participante capture_repartijaId body toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "POST"
            , headers =
                List.filterMap identity
                    [ Maybe.map (Http.header "X-Participante") header_X_Participante
                    ]
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "repartijas"
                    , (capture_repartijaId)
                    , "acciones"
                    ]
                    params
            , body =
                Http.jsonBody (jsonEncAccionDeRepartija body)
            , expect =
                Http.expectJson toMsg jsonDecResultadoAccionDeRepartija
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

postGrupoByIdFreeze : (Maybe ULID) -> ULID -> (Result Http.Error  (Grupo)  -> msg) -> Cmd msg
postGrupoByIdFreeze header_X_Participante capture_id toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "POST"
            , headers =
                List.filterMap identity
                    [ Maybe.map (Http.header "X-Participante") header_X_Participante
                    ]
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "freeze"
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg jsonDecGrupo
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

deleteGrupoByIdFreeze : (Maybe ULID) -> ULID -> (Result Http.Error  (Grupo)  -> msg) -> Cmd msg
deleteGrupoByIdFreeze header_X_Participante capture_id toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "DELETE"
            , headers =
                List.filterMap identity
                    [ Maybe.map (Http.header "X-Participante") header_X_Participante
                    ]
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "freeze"
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg jsonDecGrupo
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

putGrupoByIdTasasdecambioByMoneda : (Maybe ULID) -> ULID -> Moneda -> (List TasaDeCambio) -> (Result Http.Error  ((List TasaDeCambio))  -> msg) -> Cmd msg
putGrupoByIdTasasdecambioByMoneda header_X_Participante capture_id capture_moneda body toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "PUT"
            , headers =
                List.filterMap identity
                    [ Maybe.map (Http.header "X-Participante") header_X_Participante
                    ]
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "tasas-de-cambio"
                    , (capture_moneda
                       |> (\moneda -> Json.Decode.decodeValue Json.Decode.string (jsonEncMoneda moneda) |> Result.withDefault ""))
                    ]
                    params
            , body =
                Http.jsonBody ((Json.Encode.list jsonEncTasaDeCambio) body)
            , expect =
                Http.expectJson toMsg (Json.Decode.list (jsonDecTasaDeCambio))
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

getGrupoByIdTransferencias : ULID -> (Result Http.Error  ((List Transferencia))  -> msg) -> Cmd msg
getGrupoByIdTransferencias capture_id toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "GET"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "transferencias"
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg (Json.Decode.list (jsonDecTransferencia))
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

postGrupoByIdTransferenciasByTransferenciaIdSaldar : (Maybe ULID) -> ULID -> ULID -> (Result Http.Error  (Transferencia)  -> msg) -> Cmd msg
postGrupoByIdTransferenciasByTransferenciaIdSaldar header_X_Participante capture_id capture_transferenciaId toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "POST"
            , headers =
                List.filterMap identity
                    [ Maybe.map (Http.header "X-Participante") header_X_Participante
                    ]
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "transferencias"
                    , (capture_transferenciaId)
                    , "saldar"
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg jsonDecTransferencia
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

deleteGrupoByIdTransferenciasByTransferenciaIdSaldar : (Maybe ULID) -> ULID -> ULID -> (Result Http.Error  (Transferencia)  -> msg) -> Cmd msg
deleteGrupoByIdTransferenciasByTransferenciaIdSaldar header_X_Participante capture_id capture_transferenciaId toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "DELETE"
            , headers =
                List.filterMap identity
                    [ Maybe.map (Http.header "X-Participante") header_X_Participante
                    ]
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "transferencias"
                    , (capture_transferenciaId)
                    , "saldar"
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg jsonDecTransferencia
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

postGrupoByIdTransferencias : (Maybe ULID) -> ULID -> NuevaTransferenciaParams -> (Result Http.Error  (Transferencia)  -> msg) -> Cmd msg
postGrupoByIdTransferencias header_X_Participante capture_id body toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "POST"
            , headers =
                List.filterMap identity
                    [ Maybe.map (Http.header "X-Participante") header_X_Participante
                    ]
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "transferencias"
                    ]
                    params
            , body =
                Http.jsonBody (jsonEncNuevaTransferenciaParams body)
            , expect =
                Http.expectJson toMsg jsonDecTransferencia
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

putGrupoByIdTransferenciasByTransferenciaId : (Maybe ULID) -> ULID -> ULID -> NuevaTransferenciaParams -> (Result Http.Error  (Transferencia)  -> msg) -> Cmd msg
putGrupoByIdTransferenciasByTransferenciaId header_X_Participante capture_id capture_transferenciaId body toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "PUT"
            , headers =
                List.filterMap identity
                    [ Maybe.map (Http.header "X-Participante") header_X_Participante
                    ]
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "transferencias"
                    , (capture_transferenciaId)
                    ]
                    params
            , body =
                Http.jsonBody (jsonEncNuevaTransferenciaParams body)
            , expect =
                Http.expectJson toMsg jsonDecTransferencia
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

deleteGrupoByIdTransferenciasByTransferenciaId : (Maybe ULID) -> ULID -> ULID -> (Result Http.Error  (ULID)  -> msg) -> Cmd msg
deleteGrupoByIdTransferenciasByTransferenciaId header_X_Participante capture_id capture_transferenciaId toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "DELETE"
            , headers =
                List.filterMap identity
                    [ Maybe.map (Http.header "X-Participante") header_X_Participante
                    ]
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "transferencias"
                    , (capture_transferenciaId)
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg jsonDecULID
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

postReceiptParseimage : ReceiptImageRequest -> (Result Http.Error  (ReceiptImageResponse)  -> msg) -> Cmd msg
postReceiptParseimage body toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "POST"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "receipt"
                    , "parse-image"
                    ]
                    params
            , body =
                Http.jsonBody (jsonEncReceiptImageRequest body)
            , expect =
                Http.expectJson toMsg jsonDecReceiptImageResponse
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

postAuthRequestcode : RequestCodeParams -> (Result Http.Error  (LoginChallenge)  -> msg) -> Cmd msg
postAuthRequestcode body toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "POST"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "auth"
                    , "request-code"
                    ]
                    params
            , body =
                Http.jsonBody (jsonEncRequestCodeParams body)
            , expect =
                Http.expectJson toMsg jsonDecLoginChallenge
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

postAuthVerify : VerifyParams -> (Result Http.Error  (VerifyResult)  -> msg) -> Cmd msg
postAuthVerify body toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "POST"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "auth"
                    , "verify"
                    ]
                    params
            , body =
                Http.jsonBody (jsonEncVerifyParams body)
            , expect =
                Http.expectJson toMsg jsonDecVerifyResult
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

postAuthRegister : RegisterParams -> (Result Http.Error  (User)  -> msg) -> Cmd msg
postAuthRegister body toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "POST"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "auth"
                    , "register"
                    ]
                    params
            , body =
                Http.jsonBody (jsonEncRegisterParams body)
            , expect =
                Http.expectJson toMsg jsonDecUser
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

postAuthLogout : (Result Http.Error  (String)  -> msg) -> Cmd msg
postAuthLogout toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "POST"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "auth"
                    , "logout"
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg Json.Decode.string
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

postAuthRefresh : (Result Http.Error  (User)  -> msg) -> Cmd msg
postAuthRefresh toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "POST"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "auth"
                    , "refresh"
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg jsonDecUser
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

getMe : (Result Http.Error  (User)  -> msg) -> Cmd msg
getMe toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "GET"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "me"
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg jsonDecUser
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

putMe : UpdateMeParams -> (Result Http.Error  (User)  -> msg) -> Cmd msg
putMe body toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "PUT"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "me"
                    ]
                    params
            , body =
                Http.jsonBody (jsonEncUpdateMeParams body)
            , expect =
                Http.expectJson toMsg jsonDecUser
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

getMeGrupos : (Result Http.Error  ((List GrupoParaUsuario))  -> msg) -> Cmd msg
getMeGrupos toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "GET"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "me"
                    , "grupos"
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg (Json.Decode.list (jsonDecGrupoParaUsuario))
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

putGrupoByIdParticipantesByParticipanteIdClaim : ULID -> ULID -> (Result Http.Error  (ClaimParticipanteResult)  -> msg) -> Cmd msg
putGrupoByIdParticipantesByParticipanteIdClaim capture_id capture_participanteId toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "PUT"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "participantes"
                    , (capture_participanteId)
                    , "claim"
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg jsonDecClaimParticipanteResult
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

postGrupoByIdParticipantesMe : ULID -> ParticipanteAddParams -> (Result Http.Error  (ClaimParticipanteResult)  -> msg) -> Cmd msg
postGrupoByIdParticipantesMe capture_id body toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "POST"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "participantes"
                    , "me"
                    ]
                    params
            , body =
                Http.jsonBody (jsonEncParticipanteAddParams body)
            , expect =
                Http.expectJson toMsg jsonDecClaimParticipanteResult
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

deleteGrupoByIdParticipantesByParticipanteIdClaim : ULID -> ULID -> (Result Http.Error  (Participante)  -> msg) -> Cmd msg
deleteGrupoByIdParticipantesByParticipanteIdClaim capture_id capture_participanteId toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "DELETE"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "grupo"
                    , (capture_id)
                    , "participantes"
                    , (capture_participanteId)
                    , "claim"
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg jsonDecParticipante
            , timeout =
                Nothing
            , tracker =
                Nothing
            }

getHealth : (Result Http.Error  (String)  -> msg) -> Cmd msg
getHealth toMsg =
    let
        params =
            List.filterMap identity
            (List.concat
                [])
    in
        Http.request
            { method =
                "GET"
            , headers =
                []
            , url =
                Url.Builder.crossOrigin "/api"
                    [ "health"
                    ]
                    params
            , body =
                Http.emptyBody
            , expect =
                Http.expectJson toMsg Json.Decode.string
            , timeout =
                Nothing
            , tracker =
                Nothing
            }
