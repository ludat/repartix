module Models.TusGrupos exposing (Clave, TusGrupos, clave, fetching, loaded, notFetched, shouldFetch, vigentes)

import Dict exposing (Dict)
import Generated.Api exposing (GrupoConNombre, ULID, User)
import Models.PreferenciasDeGrupo exposing (PreferenciasDeGrupo)
import RemoteData exposing (RemoteData(..), WebData)


type alias Clave =
    { usuario : Maybe ULID
    , gruposConParticipanteGuardado : List ULID
    }


type TusGrupos
    = NotFetched
    | Fetched Clave (WebData (List GrupoConNombre))


notFetched : TusGrupos
notFetched =
    NotFetched


clave : WebData User -> Dict ULID PreferenciasDeGrupo -> Maybe Clave
clave currentUser preferencias =
    let
        conParticipante =
            preferencias
                |> Dict.filter (\_ preferenciasDelGrupo -> preferenciasDelGrupo.participanteId /= Nothing)
                |> Dict.keys
    in
    case currentUser of
        Success user ->
            Just { usuario = Just user.id, gruposConParticipanteGuardado = conParticipante }

        Loading ->
            Nothing

        NotAsked ->
            Just { usuario = Nothing, gruposConParticipanteGuardado = conParticipante }

        Failure _ ->
            Just { usuario = Nothing, gruposConParticipanteGuardado = conParticipante }


vigentes : Maybe Clave -> TusGrupos -> WebData (List GrupoConNombre)
vigentes claveActual tusGrupos =
    case ( claveActual, tusGrupos ) of
        ( Just actual, Fetched fetchedFor grupos ) ->
            if actual == fetchedFor then
                grupos

            else
                Loading

        _ ->
            Loading


shouldFetch : Clave -> TusGrupos -> Bool
shouldFetch claveActual tusGrupos =
    case tusGrupos of
        Fetched fetchedFor grupos ->
            fetchedFor /= claveActual || RemoteData.isFailure grupos

        NotFetched ->
            True


fetching : Clave -> TusGrupos
fetching claveActual =
    Fetched claveActual Loading


loaded : Clave -> WebData (List GrupoConNombre) -> TusGrupos -> TusGrupos
loaded fetchedFor grupos tusGrupos =
    case tusGrupos of
        Fetched actual _ ->
            if actual == fetchedFor then
                Fetched fetchedFor grupos

            else
                tusGrupos

        NotFetched ->
            tusGrupos
