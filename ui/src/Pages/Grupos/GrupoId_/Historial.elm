module Pages.Grupos.GrupoId_.Historial exposing (Model, Msg, VistoAlEntrar, page)

import Components.ErrorDePagina as ErrorDePagina
import Components.PagoDetalleModal as PagoDetalleModal
import Components.TransferenciaModal as TransferenciaModal
import Dict
import Effect exposing (Effect)
import Generated.Api as Api exposing (AccionEnRepartija(..), Cambio, CambioDePagadoYConsumido, DistribucionDeEvento(..), Evento, Grupo, LecturaDeEvento(..), Moneda, Novedades, PaginaDeEventos, TipoEvento(..), ULID)
import Html exposing (Html, a, button, div, i, li, span, text, ul)
import Html.Attributes as Attr exposing (class)
import Html.Events exposing (onClick)
import Http
import Json.Decode
import Json.Encode
import Layouts
import List.Extra
import Models.Moneda as Moneda
import Models.Monto as Monto
import Models.Store as Store
import Models.Store.Types exposing (Store)
import Page exposing (Page)
import RemoteData exposing (RemoteData(..), WebData)
import Route exposing (Route)
import Route.Path as Path
import Shared
import Time exposing (Zone)
import Utils.Day as Day
import Utils.Http exposing (viewHttpError)
import Utils.Posix as Posix exposing (Posix)
import Utils.Telemetry as Telemetry
import View exposing (View)


page : Shared.Model -> Route { grupoId : String } -> Page Model Msg
page shared route =
    Page.new
        { init = \() -> init route.params.grupoId (Shared.participantePropio shared route.params.grupoId) shared.store
        , update = update
        , subscriptions = \_ -> Sub.none
        , view = view shared.store shared.timezone shared.now
        }
        |> Page.withLayout (\_ -> Layouts.Default_Grupo {})


type alias Model =
    { grupoId : ULID
    , participantePropio : Maybe ULID
    , eventos : List Evento
    , siguiente : Maybe ULID
    , pedido : WebData ()
    , vistoAlEntrar : VistoAlEntrar
    , marcado : Bool
    }


type VistoAlEntrar
    = SinParticipante
    | Averiguando
    | VioHasta (Maybe ULID)


init : ULID -> Maybe ULID -> Store -> ( Model, Effect Msg )
init grupoId participantePropio store =
    ( { grupoId = grupoId
      , participantePropio = participantePropio
      , eventos = []
      , siguiente = Nothing
      , pedido = Loading
      , marcado = False
      , vistoAlEntrar =
            case participantePropio of
                Just _ ->
                    Averiguando

                Nothing ->
                    SinParticipante
      }
    , Effect.batch
        [ Store.ensureGrupo grupoId store
        , Store.ensurePagos grupoId store
        , Store.ensureTransferencias grupoId
        , pedirPagina grupoId Nothing
        , case participantePropio of
            Just participanteId ->
                Effect.sendCmd (Api.getGrupoByIdParticipantesByParticipanteIdNovedades grupoId participanteId NovedadesRecibidas)

            Nothing ->
                Effect.none
        ]
    )


type Msg
    = PaginaRecibida (Result Http.Error PaginaDeEventos)
    | NovedadesRecibidas (Result Http.Error Novedades)
    | CargarMas
    | AbrirPopup PagoDetalleModal.Ruta


pedirPagina : ULID -> Maybe ULID -> Effect Msg
pedirPagina grupoId antesDe =
    Effect.sendCmd (Api.getGrupoByIdEventos grupoId antesDe PaginaRecibida)


update : Msg -> Model -> ( Model, Effect Msg )
update msg model =
    case msg of
        PaginaRecibida (Ok pagina) ->
            let
                ( marcado, efecto ) =
                    marcarLoVisto
                        { model
                            | eventos = model.eventos ++ pagina.eventos
                            , siguiente = pagina.siguiente
                            , pedido = Success ()
                        }
            in
            ( marcado, Effect.batch [ Effect.actualizarHora, efecto ] )

        PaginaRecibida (Err error) ->
            ( { model | pedido = Failure error }, Effect.none )

        NovedadesRecibidas (Ok novedades) ->
            let
                ( marcado, efecto ) =
                    marcarLoVisto { model | vistoAlEntrar = VioHasta novedades.ultimoVisto }
            in
            ( marcado
            , Effect.batch
                [ model.participantePropio
                    |> Maybe.map (\participanteId -> Store.setNovedades model.grupoId participanteId novedades)
                    |> Maybe.withDefault Effect.none
                , efecto
                ]
            )

        NovedadesRecibidas (Err _) ->
            ( { model | vistoAlEntrar = SinParticipante }, Effect.none )

        CargarMas ->
            case model.siguiente of
                Just cursor ->
                    ( { model | pedido = Loading }, pedirPagina model.grupoId (Just cursor) )

                Nothing ->
                    ( model, Effect.none )

        AbrirPopup ruta ->
            ( model, Effect.replaceRoute ruta )


marcarLoVisto : Model -> ( Model, Effect Msg )
marcarLoVisto model =
    case ( model.participantePropio, model.vistoAlEntrar, List.head model.eventos ) of
        ( Just participanteId, VioHasta visto, Just ultimo ) ->
            if not model.marcado && Just ultimo.id /= visto && esPosterior visto ultimo then
                ( { model | marcado = True }, Store.marcarVisto model.grupoId participanteId ultimo.id )

            else
                ( model, Effect.none )

        _ ->
            ( model, Effect.none )


esPosterior : Maybe ULID -> Evento -> Bool
esPosterior visto evento =
    case visto of
        Just hasta ->
            evento.id > hasta

        Nothing ->
            True


esNovedad : Model -> Evento -> Bool
esNovedad model evento =
    case model.vistoAlEntrar of
        VioHasta visto ->
            esPosterior visto evento && evento.actor.participante /= model.participantePropio

        _ ->
            False


view : Store -> Zone -> Posix -> Model -> View Msg
view store zone ahora model =
    case Store.getGrupo model.grupoId store of
        Failure (Http.BadStatus 404) ->
            { title = "Grupo inexistente"
            , body =
                [ ErrorDePagina.view
                    { tipo = ErrorDePagina.NoExiste
                    , titulo = "Este grupo no existe"
                    , detalle = [ text "Revisá que el link esté bien." ]
                    }
                ]
            }

        Success grupo ->
            let
                contexto =
                    { grupo = grupo
                    , pagos = idsCargados .pagoId (Store.getPagos model.grupoId store)
                    , transferencias = idsCargados .id (Store.getTransferencias model.grupoId store)
                    , participantePropio = model.participantePropio
                    , pagosConRepartija =
                        Store.getPagos model.grupoId store
                            |> RemoteData.map (List.filter (\p -> p.resumen.participantesEnRepartija /= Nothing) >> List.map .pagoId)
                            |> RemoteData.withDefault []
                    }
            in
            { title = "Historial - " ++ grupo.nombre
            , body = [ viewHistorial zone ahora contexto model ]
            }

        _ ->
            { title = "Historial"
            , body = [ div [ class "container-fluid py-4 text-muted" ] [ text "Cargando..." ] ]
            }


type alias Contexto =
    { grupo : Grupo
    , pagos : List ULID
    , transferencias : List ULID
    , participantePropio : Maybe ULID
    , pagosConRepartija : List ULID
    }


idsCargados : (a -> ULID) -> WebData (List a) -> List ULID
idsCargados id datos =
    datos
        |> RemoteData.map (List.map id)
        |> RemoteData.withDefault []


viewHistorial : Zone -> Posix -> Contexto -> Model -> Html Msg
viewHistorial zone ahora contexto model =
    div [ class "container py-4", Attr.style "max-width" "960px" ]
        [ Html.h2 [ class "mb-4" ] [ text "Historial del grupo" ]
        , if List.isEmpty model.eventos && model.pedido == Success () then
            div [ class "text-muted" ] [ text "Todavía no pasó nada en este grupo." ]

          else
            ul [ class "list-group" ] (viewEventos zone ahora contexto model)
        , viewPie model
        ]


viewEventos : Zone -> Posix -> Contexto -> Model -> List (Html Msg)
viewEventos zone ahora contexto model =
    let
        verEvento evento =
            viewEvento zone ahora contexto (esNovedad model evento) evento
    in
    case model.vistoAlEntrar of
        VioHasta (Just visto) ->
            let
                ( posteriores, anteriores ) =
                    List.Extra.span (esPosterior (Just visto)) model.eventos
            in
            if List.any (esNovedad model) posteriores && not (List.isEmpty anteriores) then
                List.map verEvento posteriores
                    ++ li [ class "list-group-item text-center small text-muted bg-body-tertiary py-1" ]
                        [ text "Ya vistas" ]
                    :: List.map verEvento anteriores

            else
                List.map verEvento model.eventos

        _ ->
            List.map verEvento model.eventos


viewPie : Model -> Html Msg
viewPie model =
    case model.pedido of
        Loading ->
            div [ class "text-muted py-3" ] [ text "Cargando..." ]

        Failure error ->
            div [ class "py-3" ]
                [ div [ class "text-danger" ] [ text "No pudimos cargar el historial." ]
                , viewHttpError error
                ]

        _ ->
            case model.siguiente of
                Just _ ->
                    div [ class "py-3 text-center" ]
                        [ button
                            [ class "btn btn-outline-secondary"
                            , onClick CargarMas
                            , Telemetry.click "historial.cargar_mas"
                            ]
                            [ text "Cargar más" ]
                        ]

                Nothing ->
                    text ""


viewEvento : Zone -> Posix -> Contexto -> Bool -> Evento -> Html Msg
viewEvento zone ahora contexto nuevo evento =
    let
        grupo =
            contexto.grupo

        contenido =
            case evento.evento of
                Legible tipo ->
                    { lineas = describir grupo.monedaPorDefecto (nombreDe grupo) evento.actor.participante contexto.participantePropio tipo
                    , pagadoYConsumido = pagadoYConsumidoCompleto grupo.monedaPorDefecto (nombreDe grupo) tipo
                    , seccion = Just (seccionDe tipo)
                    , crudo = Nothing
                    }

                Ilegible ilegible ->
                    { lineas = [ [ Texto "Hubo un cambio que no podemos mostrar" ] ]
                    , pagadoYConsumido = []
                    , seccion = Nothing
                    , crudo = Just ilegible
                    }

        ( principal, detalles ) =
            case contenido.lineas of
                primera :: resto ->
                    ( primera, resto )

                [] ->
                    ( [], [] )

        pagadoYConsumido =
            contenido.pagadoYConsumido

        verPartes =
            List.map (viewParte contexto)
    in
    li [ class "list-group-item d-flex flex-wrap align-items-baseline column-gap-3 row-gap-1 py-3" ]
        [ span
            [ class "text-nowrap"
            , Attr.style "min-width" "9.5rem"
            , Attr.title (Posix.completo zone evento.ocurridoAt)
            ]
            [ text (Posix.relativo ahora evento.ocurridoAt) ]
        , span [ class "text-nowrap", Attr.style "min-width" "7.5rem" ] (viewActor contexto evento)
        , div [ class "flex-grow-1", Attr.style "min-width" "12rem" ]
            ((if nuevo then
                span [ class "badge text-bg-primary me-2" ] [ text "Nueva" ]

              else
                text ""
             )
                :: verPartes principal
                ++ [ if List.isEmpty detalles then
                        text ""

                     else
                        ul [ class "small text-muted mb-0 mt-1" ] (List.map (\detalle -> li [] (verPartes detalle)) detalles)
                   , if List.isEmpty pagadoYConsumido then
                        text ""

                     else
                        Html.details [ class "small text-muted mt-1" ]
                            [ Html.summary [] [ text "Ver cómo cambió lo que pagó y consumió cada uno" ]
                            , ul [ class "mb-0" ] (List.map (\linea -> li [] (verPartes linea)) pagadoYConsumido)
                            ]
                   , case contenido.crudo of
                        Just ilegible ->
                            Html.details [ class "small text-muted mt-1" ]
                                [ Html.summary [] [ text "Ver el evento tal como está guardado" ]
                                , div [ class "mt-1" ] [ text "Tipo: ", Html.code [] [ text ilegible.tipo ] ]
                                , Html.pre [ class "mb-0 mt-1 p-2 bg-body-tertiary rounded small" ] [ text (jsonLegible ilegible.contenido) ]
                                ]

                        Nothing ->
                            text ""
                   ]
            )
        , case contenido.seccion of
            Just seccion ->
                a
                    [ class "ms-auto link-secondary text-decoration-none text-nowrap"
                    , Path.href (seccionPath seccion grupo.id)
                    ]
                    [ text (seccionNombre seccion) ]

            Nothing ->
                text ""
        ]


viewActor : Contexto -> Evento -> List (Html Msg)
viewActor contexto evento =
    case evento.actor.participante of
        Just participanteId ->
            [ if conSuCuenta contexto.grupo evento then
                i [ class "bi bi-person-check text-success me-1", Attr.title "Lo hizo con su propia cuenta" ] []

              else
                text ""
            , viewParte contexto (Enlace (nombreDe contexto.grupo participanteId) (AParticipante participanteId))
            ]

        Nothing ->
            [ span [ class "text-muted" ] [ text "Alguien" ] ]


conSuCuenta : Grupo -> Evento -> Bool
conSuCuenta grupo evento =
    case ( evento.actor.userId, evento.actor.participante ) of
        ( Just userId, Just participanteId ) ->
            grupo.participantes
                |> List.Extra.find (\p -> p.id == participanteId)
                |> Maybe.andThen .user
                |> Maybe.map (\user -> user.id == userId)
                |> Maybe.withDefault False

        _ ->
            False


nombreDe : Grupo -> ULID -> String
nombreDe grupo participanteId =
    grupo.participantes
        |> List.Extra.find (\p -> p.id == participanteId)
        |> Maybe.map .nombre
        |> Maybe.withDefault "alguien que ya no está en el grupo"


type Destino
    = AlGrupo
    | AParticipante ULID
    | AGasto ULID
    | ATransferencia ULID
    | AItem { pago : ULID, repartija : ULID, item : ULID }


type Parte
    = Texto String
    | Destacado String
    | Enlace String Destino


viewParte : Contexto -> Parte -> Html Msg
viewParte contexto parte =
    case parte of
        Texto texto ->
            text texto

        Destacado texto ->
            span [ class "fw-semibold text-body" ] [ text texto ]

        Enlace texto destino ->
            if existe contexto destino then
                a (enlaceA contexto.grupo.id destino) [ text texto ]

            else
                text texto


existe : Contexto -> Destino -> Bool
existe contexto destino =
    case destino of
        AlGrupo ->
            True

        AParticipante participanteId ->
            List.any (\p -> p.id == participanteId) contexto.grupo.participantes

        AGasto pagoId ->
            List.member pagoId contexto.pagos

        ATransferencia transferenciaId ->
            List.member transferenciaId contexto.transferencias

        AItem ref ->
            List.member ref.pago contexto.pagosConRepartija


enlaceA : ULID -> Destino -> List (Html.Attribute Msg)
enlaceA grupoId destino =
    let
        desde =
            Path.Grupos_GrupoId__Historial { grupoId = grupoId }
    in
    case destino of
        AlGrupo ->
            [ Path.href (Path.Grupos_Id_ { id = grupoId }) ]

        AParticipante participanteId ->
            [ Route.href
                { path = Path.Grupos_GrupoId__Participantes { grupoId = grupoId }
                , query = Dict.empty
                , hash = Just ("participante-" ++ participanteId)
                }
            ]

        AGasto pagoId ->
            PagoDetalleModal.linkAGasto AbrirPopup desde pagoId

        ATransferencia transferenciaId ->
            TransferenciaModal.linkATransferencia AbrirPopup desde transferenciaId

        AItem ref ->
            [ Route.href
                { path = Path.Grupos_GrupoId__Repartijas_RepartijaId_ { grupoId = grupoId, repartijaId = ref.repartija }
                , query = Dict.empty
                , hash = Just ("item-" ++ ref.item)
                }
            ]


type Seccion
    = Ajustes
    | Participantes
    | Gastos
    | Transferencias


seccionDe : TipoEvento -> Seccion
seccionDe tipo =
    case tipo of
        GrupoCreado _ ->
            Ajustes

        GrupoEditado _ ->
            Ajustes

        GrupoCongelado ->
            Ajustes

        GrupoDescongelado ->
            Ajustes

        TasasDeCambioActualizadas _ ->
            Ajustes

        ParticipanteAgregado _ ->
            Participantes

        ParticipanteEditado _ ->
            Participantes

        ParticipanteBorrado _ ->
            Participantes

        ParticipanteReclamado _ ->
            Participantes

        ParticipanteLiberado _ ->
            Participantes

        PagoCreado _ ->
            Gastos

        PagoEditado _ ->
            Gastos

        PagoBorrado _ ->
            Gastos

        ItemReclamado _ ->
            Gastos

        ReclamoDeItemQuitado _ ->
            Gastos

        NoConsumioMarcado _ ->
            Gastos

        NoConsumioDesmarcado _ ->
            Gastos

        RepartijaEditada _ ->
            Gastos

        TransferenciaCreada _ ->
            Transferencias

        TransferenciaEditada _ ->
            Transferencias

        TransferenciaSaldada _ ->
            Transferencias

        TransferenciaDesaldada _ ->
            Transferencias

        TransferenciaBorrada _ ->
            Transferencias


seccionNombre : Seccion -> String
seccionNombre seccion =
    case seccion of
        Ajustes ->
            "Ajustes"

        Participantes ->
            "Participantes"

        Gastos ->
            "Gastos"

        Transferencias ->
            "Transferencias"


seccionPath : Seccion -> ULID -> Path.Path
seccionPath seccion grupoId =
    case seccion of
        Ajustes ->
            Path.Grupos_GrupoId__Settings { grupoId = grupoId }

        Participantes ->
            Path.Grupos_GrupoId__Participantes { grupoId = grupoId }

        Gastos ->
            Path.Grupos_GrupoId__Gastos { grupoId = grupoId }

        Transferencias ->
            Path.Grupos_GrupoId__Transferencias { grupoId = grupoId }


comillas : String -> String
comillas texto =
    "\"" ++ texto ++ "\""


describir : Moneda -> (ULID -> String) -> Maybe ULID -> Maybe ULID -> TipoEvento -> List (List Parte)
describir monedaPorDefecto nombre actor quienMira tipo =
    let
        esElActor participanteId =
            actor == Just participanteId

        formatear =
            formatearMonto monedaPorDefecto

        formatoDe actual cambioDeMoneda =
            formato monedaPorDefecto (monedasDe actual cambioDeMoneda)

        cambioDeMonto f c =
            Texto ("Monto " ++ f.antes c.antes ++ " → " ++ f.despues c.despues)

        participante =
            enlaceAParticipante nombre

        participanteRef ref =
            Enlace (comillas ref.nombre) (AParticipante ref.id)

        gasto ref =
            Enlace (comillas ref.nombre) (AGasto ref.id)

        item reclamo =
            enlaceAItem reclamo reclamo.item reclamo.item.nombre

        transferencia t texto =
            Enlace texto (ATransferencia t.id)

        deTransferencia t =
            (if esElActor t.from then
                [ Texto "a ", participante t.to ]

             else if esElActor t.to then
                [ Texto "de ", participante t.from ]

             else
                [ Texto "de ", participante t.from, Texto " a ", participante t.to ]
            )
                ++ [ Texto (" por " ++ formatear t.moneda t.monto) ]

        cambio campo mostrar c =
            Texto (cambioDe campo mostrar c)

        cambioDeParticipante campo c =
            [ Texto (campo ++ " "), participante c.antes, Texto " → ", participante c.despues ]

        segun participanteId propio ajeno =
            if esElActor participanteId then
                propio

            else
                ajeno
    in
    case tipo of
        GrupoCreado datos ->
            [ [ Texto "Grupo creado ", Enlace (comillas datos.nombre) AlGrupo ] ]

        GrupoEditado edicion ->
            List.filterMap identity
                [ Maybe.map (\c -> [ cambio "Cambió el Nombre" comillas c ]) edicion.nombre
                , Maybe.map (\c -> [ cambio "Cambió la Moneda" (Moneda.nombre >> comillas) c ]) edicion.monedaPorDefecto
                ]

        GrupoCongelado ->
            [ [ Texto "Activó el modo Saldar Deudas" ] ]

        GrupoDescongelado ->
            [ [ Texto "Desactivó el modo Saldar Deudas" ] ]

        ParticipanteAgregado alta ->
            segun alta.participante.id
                [ [ Texto "Se sumó al grupo" ] ]
                [ [ Texto "Agregó a ", participanteRef alta.participante ] ]

        ParticipanteEditado edicion ->
            List.filterMap identity
                [ Maybe.map
                    (\c ->
                        segun edicion.participante.id
                            [ Texto ("Cambió su nombre " ++ comillas c.antes ++ " → " ++ comillas c.despues) ]
                            [ Texto "Editó a ", Enlace (comillas c.antes) (AParticipante edicion.participante.id), Texto (" → " ++ comillas c.despues) ]
                    )
                    edicion.nombre
                , if edicion.cambiaronDatosDeCobro then
                    Just
                        (segun edicion.participante.id
                            [ Texto "Cambió sus datos de cobro" ]
                            [ Texto "Cambió los datos de cobro de ", participanteRef edicion.participante ]
                        )

                  else
                    Nothing
                ]

        ParticipanteBorrado borrado ->
            [ [ Texto "Borró a ", participanteRef borrado ] ]

        ParticipanteReclamado reclamo ->
            segun reclamo.participante.id
                [ [ Texto "Asoció su cuenta" ] ]
                [ [ Texto "Reclamó a ", participanteRef reclamo.participante ] ]

        ParticipanteLiberado reclamo ->
            segun reclamo.participante.id
                [ [ Texto "Desasoció su cuenta" ] ]
                [ [ Texto "Liberó a ", participanteRef reclamo.participante ] ]

        PagoCreado pago ->
            [ [ Texto "Agregó el gasto ", gasto pago, Texto (" por " ++ formatear pago.moneda pago.monto) ] ]

        PagoEditado edicion ->
            let
                formatoDeLaEdicion =
                    formatoDe edicion.pago.moneda edicion.moneda
            in
            [ Texto "Editó el gasto ", gasto edicion.pago ]
                :: List.filterMap identity
                    [ Maybe.map (\c -> [ cambio "Nombre" comillas c ]) edicion.nombre
                    , Maybe.map (\c -> [ cambioDeMonto formatoDeLaEdicion c ]) edicion.monto
                    , Maybe.map (\c -> [ cambio "Fecha" Day.toString c ]) edicion.fecha
                    ]
                ++ (edicion.pagadores |> Maybe.map (describirCambioDeDistribucion formatoDeLaEdicion Pagadores participante) |> Maybe.withDefault [])
                ++ (edicion.deudores |> Maybe.map (describirCambioDeDistribucion formatoDeLaEdicion Deudores participante) |> Maybe.withDefault [])
                ++ comoTeAfecta formatoDeLaEdicion quienMira edicion.pagadoYConsumido

        PagoBorrado pago ->
            [ [ Texto "Borró el gasto ", gasto pago, Texto (" por " ++ formatear pago.moneda pago.monto) ] ]

        ItemReclamado reclamo ->
            [ case reclamo.cantidad of
                Just n ->
                    [ Texto ("Reclamó " ++ String.fromInt n ++ " × "), item reclamo ]
                        ++ segun reclamo.participante [] [ Texto " para ", participante reclamo.participante ]
                        ++ [ Texto " en ", gasto reclamo.pago ]

                Nothing ->
                    segun reclamo.participante
                        [ Texto "Participó en " ]
                        [ Texto "Anotó a ", participante reclamo.participante, Texto " para participar en " ]
                        ++ [ item reclamo, Texto " de ", gasto reclamo.pago ]
            ]

        ReclamoDeItemQuitado reclamo ->
            [ segun reclamo.participante
                [ Texto
                    (case reclamo.cantidad of
                        Just _ ->
                            "Dejó de reclamar "

                        Nothing ->
                            "Dejó de participar en "
                    )
                ]
                [ Texto "Sacó a ", participante reclamo.participante, Texto " de " ]
                ++ [ item reclamo, Texto " de ", gasto reclamo.pago ]
            ]

        NoConsumioMarcado reclamo ->
            [ segun reclamo.participante
                [ Texto "Marcó que no consumió nada en " ]
                [ Texto "Marcó que ", participante reclamo.participante, Texto " no consumió nada en " ]
                ++ [ gasto reclamo.pago ]
            ]

        NoConsumioDesmarcado reclamo ->
            [ segun reclamo.participante
                [ Texto "Desmarcó que no consumió nada en " ]
                [ Texto "Desmarcó que ", participante reclamo.participante, Texto " no consumió nada en " ]
                ++ [ gasto reclamo.pago ]
            ]

        RepartijaEditada edicion ->
            [ [ Texto "Editó los items de ", gasto edicion.pago ]
            , describirAccion (formatear edicion.pago.moneda) (enlaceAItem edicion) edicion.accion
            ]

        TasasDeCambioActualizadas cambioDeTasas ->
            [ [ Texto ("Actualizó las tasas de cambio de " ++ Moneda.nombre cambioDeTasas.moneda) ] ]

        TransferenciaCreada t ->
            [ [ Texto "Registró una ", transferencia t "transferencia", Texto " " ] ++ deTransferencia t ]

        TransferenciaEditada edicion ->
            ([ Texto "Editó la ", transferencia edicion.transferencia "transferencia", Texto " " ] ++ deTransferencia edicion.transferencia)
                :: List.filterMap identity
                    [ Maybe.map (cambioDeParticipante "Quién paga") edicion.from
                    , Maybe.map (cambioDeParticipante "Quién recibe") edicion.to
                    , Maybe.map (\c -> [ cambioDeMonto (formatoDe edicion.transferencia.moneda edicion.moneda) c ]) edicion.monto
                    ]

        TransferenciaSaldada t ->
            [ [ Texto "Marcó como hecha la ", transferencia t "transferencia", Texto " " ] ++ deTransferencia t ]

        TransferenciaDesaldada t ->
            [ [ Texto "Marcó como pendiente la ", transferencia t "transferencia", Texto " " ] ++ deTransferencia t ]

        TransferenciaBorrada t ->
            [ [ Texto "Borró la ", transferencia t "transferencia", Texto " " ] ++ deTransferencia t ]


enlaceAParticipante : (ULID -> String) -> ULID -> Parte
enlaceAParticipante nombre participanteId =
    Enlace (comillas (nombre participanteId)) (AParticipante participanteId)


type alias Formato =
    { antes : Api.Monto -> String
    , despues : Api.Monto -> String
    }


formatearMonto : Moneda -> Moneda -> Api.Monto -> String
formatearMonto monedaPorDefecto moneda monto =
    Moneda.simbolo monedaPorDefecto moneda ++ " " ++ Monto.toString monto


monedasDe : Moneda -> Maybe (Cambio Moneda) -> Cambio Moneda
monedasDe actual =
    Maybe.withDefault { antes = actual, despues = actual }


formato : Moneda -> Cambio Moneda -> Formato
formato monedaPorDefecto monedas =
    { antes = formatearMonto monedaPorDefecto monedas.antes
    , despues = formatearMonto monedaPorDefecto monedas.despues
    }


pagadoYConsumidoCompleto : Moneda -> (ULID -> String) -> TipoEvento -> List (List Parte)
pagadoYConsumidoCompleto monedaPorDefecto nombre tipo =
    case tipo of
        PagoEditado edicion ->
            List.map
                (describirCambioDePagadoYConsumido (formato monedaPorDefecto (monedasDe edicion.pago.moneda edicion.moneda)) (enlaceAParticipante nombre))
                edicion.pagadoYConsumido

        _ ->
            []


type Lado
    = Pagadores
    | Deudores


describirCambioDeDistribucion : Formato -> Lado -> (ULID -> Parte) -> Cambio DistribucionDeEvento -> List (List Parte)
describirCambioDeDistribucion f lado participante cambio =
    case ( cambio.antes, cambio.despues ) of
        ( DistribucionPorPartes antes, DistribucionPorPartes despues ) ->
            describirCambioDePartes f lado participante (List.map vistaDeParte antes) (List.map vistaDeParte despues)

        ( DistribucionPorPartes _, DistribucionPorRepartija ) ->
            [ [ Texto "Pasó a repartirse por items" ] ]

        ( DistribucionPorRepartija, DistribucionPorPartes despues ) ->
            [ Texto "Dejó de repartirse por items, ahora es entre " :: enumerar participante (List.map (vistaDeParte >> .participante) despues) ]

        ( DistribucionPorRepartija, DistribucionPorRepartija ) ->
            []


describirCambioDePartes : Formato -> Lado -> (ULID -> Parte) -> List VistaDeParte -> List VistaDeParte -> List (List Parte)
describirCambioDePartes f lado participante antes despues =
    let
        idsAntes =
            List.map .participante antes

        idsDespues =
            List.map .participante despues

        textos =
            case lado of
                Pagadores ->
                    { quien = "Quién pagó ", sumo = "Sumó a los que pagaron a ", saco = "Sacó de los que pagaron a ", parte = "Lo que puso " }

                Deudores ->
                    { quien = "Quién consumió ", sumo = "Sumó al reparto a ", saco = "Sacó del reparto a ", parte = "Lo que le toca a " }
    in
    case ( idsAntes, idsDespues ) of
        ( [ uno ], [ otro ] ) ->
            if uno == otro then
                []

            else
                [ [ Texto textos.quien, participante uno, Texto " → ", participante otro ] ]

        _ ->
            let
                siHay ids describirIds =
                    if List.isEmpty ids then
                        Nothing

                    else
                        Just (describirIds (enumerar participante ids))

                cambiados =
                    despues
                        |> List.filterMap
                            (\nueva ->
                                antes
                                    |> List.Extra.find (\vieja -> vieja.participante == nueva.participante)
                                    |> Maybe.andThen
                                        (\vieja ->
                                            if vieja == nueva then
                                                Nothing

                                            else
                                                Just ( nueva.participante, vieja, nueva )
                                        )
                            )
            in
            List.filterMap identity
                [ siHay (List.filter (\id -> not (List.member id idsAntes)) idsDespues) (\nombres -> Texto textos.sumo :: nombres)
                , siHay (List.filter (\id -> not (List.member id idsDespues)) idsAntes) (\nombres -> Texto textos.saco :: nombres)
                ]
                ++ List.map
                    (\( id, vieja, nueva ) ->
                        [ Texto textos.parte, participante id, Texto (": " ++ describirParte f.antes vieja ++ " → " ++ describirParte f.despues nueva) ]
                    )
                    cambiados


type alias VistaDeParte =
    { participante : ULID
    , montoFijo : Maybe Api.Monto
    , cuota : Maybe Int
    }


vistaDeParte : Api.Parte -> VistaDeParte
vistaDeParte parte =
    case parte of
        Api.MontoFijo monto participante ->
            { participante = participante, montoFijo = Just monto, cuota = Nothing }

        Api.Ponderado cuota participante ->
            { participante = participante, montoFijo = Nothing, cuota = Just cuota }

        Api.PonderadoYMontoFijo monto cuota participante ->
            { participante = participante, montoFijo = Just monto, cuota = Just cuota }


describirParte : (Api.Monto -> String) -> VistaDeParte -> String
describirParte formatear parte =
    let
        partes n =
            if n == 1 then
                "1 parte"

            else
                String.fromInt n ++ " partes"
    in
    case ( parte.montoFijo, parte.cuota ) of
        ( Just monto, Just n ) ->
            formatear monto ++ " fijo + " ++ partes n

        ( Just monto, Nothing ) ->
            formatear monto ++ " fijo"

        ( Nothing, Just n ) ->
            partes n

        ( Nothing, Nothing ) ->
            "nada"


enumerar : (ULID -> Parte) -> List ULID -> List Parte
enumerar participante ids =
    case List.reverse ids of
        [] ->
            []

        [ uno ] ->
            [ participante uno ]

        ultimo :: anterioresAlReves ->
            List.intersperse (Texto ", ") (List.map participante (List.reverse anterioresAlReves))
                ++ [ Texto " y ", participante ultimo ]


comoTeAfecta : Formato -> Maybe ULID -> List CambioDePagadoYConsumido -> List (List Parte)
comoTeAfecta f propio pagadoYConsumido =
    let
        describirCambio { ahora, yaNo } c =
            if c.antes.valor == 0 then
                ahora ++ " " ++ f.despues c.despues

            else if c.despues.valor == 0 then
                yaNo ++ " (antes " ++ f.antes c.antes ++ ")"

            else
                ahora ++ " " ++ f.despues c.despues ++ " (antes " ++ f.antes c.antes ++ ")"
    in
    case propio |> Maybe.andThen (\p -> List.Extra.find (\c -> c.participante == p) pagadoYConsumido) of
        Nothing ->
            []

        Just cambio ->
            List.filterMap identity
                [ Maybe.map (describirCambio { ahora = "Ahora te toca", yaNo = "Ya no te toca nada" }) cambio.consumido
                , Maybe.map (describirCambio { ahora = "Ahora figura que pusiste", yaNo = "Ya no figura que pusiste nada" }) cambio.pagado
                ]
                |> List.map (\texto -> [ Destacado texto ])


describirCambioDePagadoYConsumido : Formato -> (ULID -> Parte) -> CambioDePagadoYConsumido -> List Parte
describirCambioDePagadoYConsumido f participante cambio =
    let
        deMonto verbo =
            Maybe.map (\c -> verbo ++ " " ++ f.antes c.antes ++ " → " ++ f.despues c.despues)

        montos =
            String.join " y "
                (List.filterMap identity
                    [ deMonto "pagó" cambio.pagado
                    , deMonto "consumió" cambio.consumido
                    ]
                )
    in
    [ participante cambio.participante, Texto (" " ++ montos) ]


cambioDe : String -> (a -> String) -> Cambio a -> String
cambioDe campo mostrar cambio =
    campo ++ " " ++ mostrar cambio.antes ++ " → " ++ mostrar cambio.despues


prefijoDeCantidad : Maybe Int -> String
prefijoDeCantidad cantidad =
    case cantidad of
        Just n ->
            if n > 1 then
                String.fromInt n ++ " × "

            else
                ""

        Nothing ->
            ""


enlaceAItem : { a | pago : Api.RefPago, repartija : ULID } -> Api.RefItem -> String -> Parte
enlaceAItem evento item nombre =
    Enlace (comillas nombre) (AItem { pago = evento.pago.id, repartija = evento.repartija, item = item.id })


describirAccion : (Api.Monto -> String) -> (Api.RefItem -> String -> Parte) -> AccionEnRepartija -> List Parte
describirAccion formatear item accion =
    let
        yaNoEsta ref =
            Texto (comillas ref.nombre)
    in
    case accion of
        UnidadesAgregadas ref cantidad ->
            [ Texto ("Agregó " ++ unidades cantidad ++ " a "), item ref ref.nombre ]

        UnidadesQuitadas ref cantidad ->
            [ Texto ("Quitó " ++ unidades cantidad ++ " de "), item ref ref.nombre ]

        UnidadesSeparadas ref cantidad nuevo ->
            [ Texto ("Separó " ++ unidades cantidad ++ " de "), item ref ref.nombre, Texto " en ", item nuevo nuevo.nombre ]

        RepartidoProporcionalmente ref ->
            [ Texto "Repartió ", yaNoEsta ref, Texto " entre todos, en proporción a lo que consumió cada uno" ]

        ItemAgregado ref monto cantidad ->
            [ Texto ("Agregó " ++ prefijoDeCantidad (Just cantidad)), item ref ref.nombre, Texto (" por " ++ formatear monto) ]

        ItemsUnidos ref otro nombre ->
            [ Texto "Unió ", Texto (comillas ref.nombre), Texto " y ", yaNoEsta otro, Texto " en ", item ref nombre ]


unidades : Int -> String
unidades cantidad =
    if cantidad == 1 then
        "1 unidad"

    else
        String.fromInt cantidad ++ " unidades"


jsonLegible : String -> String
jsonLegible crudo =
    case Json.Decode.decodeString Json.Decode.value crudo of
        Ok valor ->
            Json.Encode.encode 2 valor

        Err _ ->
            crudo
