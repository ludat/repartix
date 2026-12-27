module Models.Retrospectiva exposing (disponible)

import Date exposing (Date)
import Generated.Api exposing (ULID)
import Models.Grupo exposing (estaCongelado)
import Models.Store as Store
import Models.Store.Types exposing (Store)
import RemoteData exposing (RemoteData(..))
import Time


siempreDisponibleParaProbar : Bool
siempreDisponibleParaProbar =
    True


gastosMinimos : Int
gastosMinimos =
    5


disponible : Date -> ULID -> Store -> Bool
disponible hoy grupoId store =
    case ( Store.getGrupo grupoId store, Store.getPagos grupoId store ) of
        ( Success grupo, Success pagos ) ->
            siempreDisponibleParaProbar || List.length pagos > gastosMinimos && (Date.month hoy == Time.Jan || estaCongelado grupo)

        _ ->
            False
