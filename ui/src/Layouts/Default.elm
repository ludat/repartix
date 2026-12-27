module Layouts.Default exposing (Model, Msg, Props, layout)

import Browser.Events
import Changelog
import Components.Bootstrap as Bs
import Components.Retrospectiva as Retrospectiva
import Components.Toasts
import Date exposing (Date)
import Dict
import Effect exposing (Effect, Location)
import Generated.Api as Api exposing (GrupoConNombre, Lamina, ULID, User)
import Html exposing (Html, a, button, div, h5, hr, i, img, li, span, text, textarea, ul)
import Html.Attributes as Attr exposing (class, classList, type_)
import Html.Events exposing (onClick, onInput)
import Json.Decode as Decode
import Layout exposing (Layout)
import Models.Grupo exposing (grupoIdFromPath)
import Models.Opinion as Opinion exposing (Opinion(..))
import Models.Store as Store
import Models.Store.Types exposing (Store)
import Models.TusGrupos as TusGrupos
import RemoteData exposing (RemoteData(..), WebData)
import Route exposing (Route)
import Route.Path as Path
import Shared.Model as Shared
import Shared.Msg as Shared
import Utils.Telemetry as Telemetry
import Utils.Toasts
import Utils.Toasts.Types exposing (ToastLevel(..), ToastMsg, Toasts)
import View exposing (View)


type alias Props =
    { retrospectiva : Bool }


layout : Props -> Shared.Model -> Route () -> Layout () Model Msg contentMsg
layout props shared route =
    Layout.new
        { init = \() -> init (currentLocation route)
        , update = update (currentLocation route) shared.lastReadChangelog shared.today
        , view = view props shared.store (currentLocation route) shared.toasties shared.lastReadChangelog shared.today shared.currentUser (TusGrupos.vigentes (TusGrupos.clave shared.currentUser shared.preferenciasDeGrupos) shared.tusGrupos)
        , subscriptions = subscriptions (retrospectivaAbierta (currentLocation route))
        }


currentLocation : Route () -> Location
currentLocation route =
    { path = route.path, query = route.query, hash = route.hash }



-- MODEL


type alias Model =
    { navBarOpen : Bool
    , changelogOpen : Bool
    , changelogOpinion : Maybe Opinion
    , feedbackOpen : Bool
    , feedbackText : String
    , laminaDeRetrospectiva : Int
    , retrospectiva : Maybe { grupoId : ULID, laminas : WebData (List Lamina) }
    }


init : Location -> ( Model, Effect Msg )
init location =
    let
        modelo =
            { navBarOpen = False
            , changelogOpen = False
            , changelogOpinion = Nothing
            , feedbackOpen = False
            , feedbackText = ""
            , laminaDeRetrospectiva = 0
            , retrospectiva = Nothing
            }
    in
    if retrospectivaAbierta location then
        pedirRetrospectiva location modelo

    else
        ( modelo, Effect.none )


pedirRetrospectiva : Location -> Model -> ( Model, Effect Msg )
pedirRetrospectiva location model =
    case grupoIdFromPath location.path of
        Just grupoId ->
            ( { model | retrospectiva = Just { grupoId = grupoId, laminas = Loading } }
            , Effect.sendCmd (Api.getGrupoByIdRetrospectiva grupoId (RemoteData.fromResult >> LaminasDeRetrospectivaRecibidas grupoId))
            )

        Nothing ->
            ( model, Effect.none )


laminasDeRetrospectiva : Model -> WebData (List Lamina)
laminasDeRetrospectiva model =
    model.retrospectiva
        |> Maybe.map .laminas
        |> Maybe.withDefault Loading



-- UPDATE


type Msg
    = ToastMsg ToastMsg
    | ToggleNavBar
    | NavigateAndClose Path.Path
    | GoToLoginAndClose Location
    | OpenChangelog
    | CloseChangelog
    | MarkChangelogReadAndClose
    | OpinarChangelog Opinion
    | OpenFeedback
    | CloseFeedback
    | FeedbackChanged String
    | SendFeedback
    | DoLogout
    | OpenTusGrupos
    | AbrirRetrospectiva
    | CerrarRetrospectiva
    | IrALaminaDeRetrospectiva Int
    | CompartirRetrospectiva
    | VerResumenDesdeRetrospectiva
    | LaminasDeRetrospectivaRecibidas ULID (WebData (List Lamina))


update : Location -> Maybe Date -> Date -> Msg -> Model -> ( Model, Effect Msg )
update location lastReadChangelog now msg model =
    case msg of
        ToastMsg toastMsg ->
            ( model
            , Effect.sendToastMsg toastMsg
            )

        ToggleNavBar ->
            let
                abierto =
                    not model.navBarOpen
            in
            ( { model | navBarOpen = abierto }
            , if abierto then
                Effect.sendSharedMsg Shared.FetchTusGrupos

              else
                Effect.none
            )

        NavigateAndClose path ->
            ( { model | navBarOpen = False }
            , Effect.sendSharedMsg (Shared.NavigateTo path)
            )

        GoToLoginAndClose from ->
            ( { model | navBarOpen = False }
            , Effect.pushRoute
                { path = Path.Login
                , query = Dict.singleton "redirect" <| Route.toString from
                , hash = Nothing
                }
            )

        OpenChangelog ->
            ( { model | changelogOpen = True, navBarOpen = False }
            , Effect.none
            )

        CloseChangelog ->
            ( { model | changelogOpen = False }
            , Effect.none
            )

        MarkChangelogReadAndClose ->
            ( { model | changelogOpen = False }
            , Effect.sendSharedMsg Shared.MarkChangelogRead
            )

        OpinarChangelog opinion ->
            -- Las mismas novedades que muestra el modal (ver `view`).
            ( { model | changelogOpinion = Just opinion }
            , Effect.telemetryEvent
                (Telemetry.changelogFeedback
                    { opinion = Opinion.toString opinion
                    , novedades = List.map .title (Changelog.recentChangelog lastReadChangelog now)
                    }
                )
            )

        OpenFeedback ->
            ( { model | navBarOpen = False, feedbackOpen = True }
            , Effect.none
            )

        CloseFeedback ->
            ( { model | feedbackOpen = False, feedbackText = "" }
            , Effect.none
            )

        FeedbackChanged texto ->
            ( { model | feedbackText = texto }
            , Effect.none
            )

        SendFeedback ->
            -- No hay confirmación de entrega posible: el comentario se va por
            -- telemetría, no por la API, así que el toast dice que se mandó y
            -- nada más.
            ( { model | feedbackOpen = False, feedbackText = "" }
            , Effect.batch
                [ Effect.sendFeedback Telemetry.feedbackGeneral model.feedbackText
                , Utils.Toasts.pushToast ToastSuccess "¡Gracias! Comentario enviado."
                ]
            )

        DoLogout ->
            ( { model | navBarOpen = False }
            , Effect.sendSharedMsg Shared.Logout
            )

        OpenTusGrupos ->
            ( model
            , Effect.sendSharedMsg Shared.FetchTusGrupos
            )

        AbrirRetrospectiva ->
            let
                ( conLaminas, pedido ) =
                    pedirRetrospectiva location { model | laminaDeRetrospectiva = 0 }
            in
            ( conLaminas
            , Effect.batch [ pedido, Effect.pushRoute (conRetrospectiva location) ]
            )

        LaminasDeRetrospectivaRecibidas grupoId laminas ->
            if Maybe.map .grupoId model.retrospectiva == Just grupoId then
                ( { model | retrospectiva = Just { grupoId = grupoId, laminas = laminas } }
                , Effect.none
                )

            else
                ( model, Effect.none )

        VerResumenDesdeRetrospectiva ->
            case grupoIdFromPath location.path of
                Just grupoId ->
                    ( model
                    , Effect.pushRoute { path = Path.Grupos_Id_ { id = grupoId }, query = Dict.empty, hash = Nothing }
                    )

                Nothing ->
                    ( model, Effect.none )

        CerrarRetrospectiva ->
            ( model
            , Effect.replaceRoute { location | query = Dict.remove parametroDeRetrospectiva location.query }
            )

        IrALaminaDeRetrospectiva lamina ->
            ( { model | laminaDeRetrospectiva = clamp 0 (Retrospectiva.cantidadDePantallas (laminasDeRetrospectiva model) - 1) lamina }
            , Effect.none
            )

        CompartirRetrospectiva ->
            ( model
            , Effect.compartirImagen { selector = "#retrospectiva .retrospectiva-historia", nombre = "retrospectiva" }
            )


subscriptions : Bool -> Model -> Sub Msg
subscriptions abierta model =
    if abierta then
        Browser.Events.onKeyDown
            (Decode.field "key" Decode.string
                |> Decode.andThen
                    (\tecla ->
                        case tecla of
                            "ArrowLeft" ->
                                Decode.succeed (IrALaminaDeRetrospectiva (model.laminaDeRetrospectiva - 1))

                            "ArrowRight" ->
                                Decode.succeed (IrALaminaDeRetrospectiva (model.laminaDeRetrospectiva + 1))

                            "Escape" ->
                                Decode.succeed CerrarRetrospectiva

                            _ ->
                                Decode.fail tecla
                    )
            )

    else
        Sub.none



-- VIEW


view :
    Props
    -> Store
    -> Location
    -> Toasts
    -> Maybe Date
    -> Date
    -> WebData User
    -> WebData (List GrupoConNombre)
    -> { toContentMsg : Msg -> contentMsg, content : View contentMsg, model : Model }
    -> View contentMsg
view props store location toasts lastReadChangelog now currentUser tusGrupos { toContentMsg, model, content } =
    let
        recentEntries =
            Changelog.recentChangelog lastReadChangelog now

        unread =
            List.length recentEntries
    in
    { title =
        if content.title == "" then
            "Repartix"

        else
            content.title
    , body =
        [ Html.map toContentMsg <|
            viewNavbar props.retrospectiva location unread currentUser tusGrupos
        , Html.map toContentMsg <|
            viewOffcanvas location model unread currentUser tusGrupos
        , Html.map toContentMsg <|
            viewChangelogModal model recentEntries
        , Html.map toContentMsg <|
            viewFeedbackModal model
        , Html.map toContentMsg <|
            Components.Toasts.view ToastMsg toasts
        , Html.map toContentMsg <|
            viewRetrospectiva store location model
        ]
            ++ content.body
    }


viewNavbar : Bool -> Location -> Int -> WebData User -> WebData (List GrupoConNombre) -> Html Msg
viewNavbar retrospectiva location unread currentUser tusGrupos =
    Bs.navbar [ Attr.id "navbar" ]
        [ button
            [ type_ "button"
            , class "navbar-toggler border-0 me-2"
            , Attr.attribute "aria-label" "Abrir menú"
            , Telemetry.click "navbar.open_menu"
            , onClick ToggleNavBar
            ]
            [ span [ class "navbar-toggler-icon" ] [] ]
        , Bs.navbarBrand [ Attr.href "#", class "py-0" ]
            [ img [ Attr.src "/logo.svg", Attr.alt "Repartix", Attr.height 28 ] [] ]
        , viewBotonDeRetrospectiva retrospectiva
        , div [ class "ms-auto d-flex align-items-center gap-2" ]
            [ viewTusGrupos location currentUser tusGrupos
            , if unread > 0 then
                button
                    [ type_ "button"
                    , class "btn btn-link text-reset position-relative p-1"
                    , Attr.attribute "aria-label" ("Ver " ++ String.fromInt unread ++ " novedades")
                    , Telemetry.click "navbar.changelog"
                    , onClick OpenChangelog
                    ]
                    [ i [ class "bi bi-bell-fill" ] []
                    , Bs.badge "bg-danger rounded-pill position-absolute top-0 start-100 translate-middle"
                        [ Attr.style "font-size" "0.65em" ]
                        [ text (String.fromInt unread) ]
                    ]

              else
                text ""
            , viewUserIcon location currentUser
            ]
        ]


viewBotonDeRetrospectiva : Bool -> Html Msg
viewBotonDeRetrospectiva disponible =
    if disponible then
        button
            [ type_ "button"
            , Attr.id "navbar-retrospectiva"
            , class "btn btn-link p-1 lh-1"
            , Attr.title "Retrospectiva del grupo"
            , Attr.attribute "aria-label" "Ver la retrospectiva del grupo"
            , Telemetry.click "navbar.retrospectiva"
            , onClick AbrirRetrospectiva
            ]
            [ img [ Attr.src "/retrospectiva/icono.png", Attr.alt "", Attr.width 32, Attr.height 32 ] [] ]

    else
        text ""


viewRetrospectiva : Store -> Location -> Model -> Html Msg
viewRetrospectiva store location model =
    case ( retrospectivaAbierta location, grupoIdFromPath location.path ) of
        ( True, Just grupoId ) ->
            case Store.getGrupo grupoId store of
                Success grupo ->
                    Retrospectiva.view
                        { onCerrar = CerrarRetrospectiva
                        , onIrA = IrALaminaDeRetrospectiva
                        , onCompartir = CompartirRetrospectiva
                        , onVerResumen = VerResumenDesdeRetrospectiva
                        }
                        model.laminaDeRetrospectiva
                        grupo
                        (laminasDeRetrospectiva model)

                _ ->
                    text ""

        _ ->
            text ""


parametroDeRetrospectiva : String
parametroDeRetrospectiva =
    "retrospectiva"


retrospectivaAbierta : Location -> Bool
retrospectivaAbierta location =
    Dict.member parametroDeRetrospectiva location.query


conRetrospectiva : Location -> Location
conRetrospectiva location =
    { location | query = Dict.insert parametroDeRetrospectiva "" location.query }


viewTusGrupos : Location -> WebData User -> WebData (List GrupoConNombre) -> Html Msg
viewTusGrupos location currentUser tusGrupos =
    if RemoteData.isLoading currentUser then
        text ""

    else
        div [ class "dropdown d-none d-sm-block" ]
            [ button
                [ type_ "button"
                , class "btn btn-link text-reset text-decoration-none p-1 d-flex align-items-center gap-1"
                , Attr.attribute "data-bs-toggle" "dropdown"
                , Attr.attribute "aria-expanded" "false"
                , Attr.attribute "aria-label" "Tus grupos"
                , Telemetry.click "navbar.tus_grupos"
                , onClick OpenTusGrupos
                ]
                [ i [ class "bi bi-people fs-5" ] []
                , span [] [ text "Tus grupos" ]
                , i [ class "bi bi-chevron-down small" ] []
                ]
            , ul [ Attr.id "navbar-tus-grupos", class "dropdown-menu dropdown-menu-end", Attr.style "min-width" "16rem", Attr.style "max-width" "20rem" ] <|
                viewTusGruposItems tusGrupos
                    ++ viewTusGruposPie location currentUser
            ]


viewTusGruposItems : WebData (List GrupoConNombre) -> List (Html Msg)
viewTusGruposItems tusGrupos =
    case tusGrupos of
        Success [] ->
            [ li [] [ span [ class "dropdown-item-text text-body-secondary small" ] [ text "Todavía no estás en ningún grupo." ] ] ]

        Success grupos ->
            List.map
                (\grupo ->
                    li []
                        [ a
                            [ class "dropdown-item text-truncate"
                            , Path.href (Path.Grupos_Id_ { id = grupo.id })
                            , Telemetry.click "navbar.abrir_grupo"
                            ]
                            [ text grupo.nombre ]
                        ]
                )
                grupos

        Failure _ ->
            [ li [] [ span [ class "dropdown-item-text text-danger small" ] [ text "No pudimos cargar tus grupos." ] ] ]

        _ ->
            [ li [] [ span [ class "dropdown-item-text" ] [ Bs.spinner [] ] ] ]


viewTusGruposPie : Location -> WebData User -> List (Html Msg)
viewTusGruposPie location currentUser =
    case currentUser of
        Success _ ->
            []

        _ ->
            [ li [] [ hr [ class "dropdown-divider" ] [] ]
            , li []
                [ span [ class "dropdown-item-text small text-body-secondary" ]
                    [ text "Los recordamos solo en este navegador. "
                    , a [ Attr.href "#", Telemetry.click "navbar.tus_grupos_login", onClick (GoToLoginAndClose location) ] [ text "Iniciá sesión" ]
                    , text " para tenerlos en todos tus dispositivos."
                    ]
                ]
            ]


viewUserIcon : Location -> WebData User -> Html Msg
viewUserIcon location currentUser =
    case currentUser of
        Success user ->
            viewUserMenu user

        Loading ->
            span [ class "p-1 text-body-secondary", Attr.attribute "aria-label" "Cargando sesión" ]
                [ i [ class "bi bi-person fs-5" ] [] ]

        _ ->
            button
                [ type_ "button"
                , class "btn btn-link text-reset text-decoration-none p-1 d-flex align-items-center gap-1"
                , Telemetry.click "navbar.login"
                , onClick (GoToLoginAndClose location)
                ]
                [ i [ class "bi bi-person fs-5" ] []
                , span [] [ text "Acceder" ]
                ]


viewUserMenu : User -> Html Msg
viewUserMenu user =
    div [ class "dropdown" ]
        [ button
            [ type_ "button"
            , class "btn btn-link text-reset text-decoration-none p-1 d-flex align-items-center gap-1 dropdown-toggle"
            , Attr.attribute "data-bs-toggle" "dropdown"
            , Attr.attribute "aria-expanded" "false"
            , Attr.attribute "aria-label" "Cuenta"
            ]
            [ i [ class "bi bi-person-circle fs-5" ] []
            , span [ class "text-truncate", Attr.style "max-width" "10rem" ] [ text user.nombre ]
            ]
        , ul [ Attr.id "navbar-menu-cuenta", class "dropdown-menu dropdown-menu-end" ]
            [ li [] [ span [ class "dropdown-header text-truncate" ] [ text user.email ] ]
            , li [] [ hr [ class "dropdown-divider" ] [] ]
            , li []
                [ button
                    [ type_ "button", class "dropdown-item", Telemetry.click "navbar.account", onClick (NavigateAndClose Path.Cuenta) ]
                    [ text "Mi cuenta" ]
                ]
            , li []
                [ button
                    [ type_ "button", class "dropdown-item", Telemetry.click "navbar.logout", onClick DoLogout ]
                    [ text "Cerrar sesión" ]
                ]
            ]
        ]


{-| The global app menu shown in the offcanvas, identical on every page. Items
that don't have a page/feature yet render as non-functional placeholders.
-}
viewOffcanvas : Location -> Model -> Int -> WebData User -> WebData (List GrupoConNombre) -> Html Msg
viewOffcanvas location model unread currentUser tusGrupos =
    let
        menuLink : String -> Msg -> List (Html Msg) -> Html Msg
        menuLink track msg children =
            a
                [ class "nav-link"
                , Attr.href "#"
                , Telemetry.click track
                , onClick msg
                ]
                children

        menuPlaceholder : String -> Html Msg
        menuPlaceholder label =
            span
                [ class "nav-link disabled d-flex align-items-center justify-content-between"
                , Attr.attribute "aria-disabled" "true"
                ]
                [ text label
                , Bs.badge "bg-secondary-subtle text-secondary-emphasis rounded-pill ms-2"
                    []
                    [ text "Próximamente" ]
                ]
    in
    div []
        [ if model.navBarOpen then
            div
                [ class "offcanvas-backdrop fade show"
                , Telemetry.click "menu.close_backdrop"
                , onClick ToggleNavBar
                ]
                []

          else
            text ""
        , div
            [ Attr.id "menu-lateral"
            , classList
                [ ( "offcanvas offcanvas-start", True )
                , ( "show", model.navBarOpen )
                ]
            , Attr.attribute "tabindex" "-1"
            ]
            [ div [ class "offcanvas-header" ]
                [ h5 [ class "offcanvas-title" ]
                    [ img [ Attr.src "/logo.svg", Attr.alt "Repartix", Attr.height 28, class "d-block" ] [] ]
                , button
                    [ type_ "button"
                    , class "btn-close"
                    , Attr.attribute "aria-label" "Cerrar"
                    , Telemetry.click "menu.close"
                    , onClick ToggleNavBar
                    ]
                    []
                ]
            , div [ class "offcanvas-body d-flex flex-column h-100" ]
                [ div [ class "nav nav-pills flex-column" ]
                    [ menuLink "menu.home" (NavigateAndClose Path.Home_) [ text "Inicio" ]
                    , menuLink "menu.changelog"
                        OpenChangelog
                        [ text "Novedades"
                        , if unread > 0 then
                            Bs.badge "bg-danger rounded-pill ms-2"
                                []
                                [ text (String.fromInt unread) ]

                          else
                            text ""
                        ]
                    , menuPlaceholder "Ajustes generales"
                    , menuPlaceholder "Consejos"
                    , menuLink "menu.feedback" OpenFeedback [ text "Enviar comentarios" ]
                    , menuPlaceholder "Documentación"
                    ]
                , div [ class "nav nav-pills flex-column border-top pt-2 mt-2" ]
                    [ menuLink "menu.new_grupo" (NavigateAndClose Path.Home_) [ text "Crear nuevo Grupo" ]
                    ]
                , viewTusGruposEnMenu currentUser tusGrupos
                , div [ class "nav nav-pills flex-column border-top pt-2 mt-2" ] <|
                    case currentUser of
                        Success user ->
                            [ span [ class "nav-link disabled text-truncate" ]
                                [ text ("Sesión: " ++ user.email) ]
                            , menuLink "menu.account" (NavigateAndClose Path.Cuenta) [ text "Mi cuenta" ]
                            , menuLink "menu.logout" DoLogout [ text "Cerrar sesión" ]
                            ]

                        _ ->
                            [ menuLink "menu.login" (GoToLoginAndClose location) [ text "Iniciar sesión" ] ]
                , div [ class "nav nav-pills flex-column border-top pt-2 mt-auto" ]
                    [ menuPlaceholder "Idioma: Español" ]
                , div [ class "nav nav-pills flex-column border-top pt-2" ]
                    [ menuPlaceholder "Reportar problema" ]
                ]
            ]
        ]


viewTusGruposEnMenu : WebData User -> WebData (List GrupoConNombre) -> Html Msg
viewTusGruposEnMenu currentUser tusGrupos =
    if RemoteData.isLoading currentUser then
        text ""

    else
        div [ Attr.id "menu-tus-grupos", class "nav nav-pills flex-column border-top pt-2 mt-2" ] <|
            span [ class "nav-link disabled small text-uppercase" ] [ text "Tus grupos" ]
                :: (case tusGrupos of
                        Success [] ->
                            [ span [ class "nav-link disabled small" ] [ text "Todavía no estás en ningún grupo." ] ]

                        Success grupos ->
                            List.map
                                (\grupo ->
                                    a
                                        [ class "nav-link text-truncate"
                                        , Attr.href "#"
                                        , Telemetry.click "menu.abrir_grupo"
                                        , onClick (NavigateAndClose (Path.Grupos_Id_ { id = grupo.id }))
                                        ]
                                        [ text grupo.nombre ]
                                )
                                grupos

                        Failure _ ->
                            [ span [ class "nav-link text-danger small" ] [ text "No pudimos cargar tus grupos." ] ]

                        _ ->
                            [ span [ class "nav-link" ] [ Bs.spinner [] ] ]
                   )
                ++ (case currentUser of
                        Success _ ->
                            []

                        _ ->
                            [ span [ class "nav-link disabled small" ] [ text "Los recordamos solo en este navegador." ] ]
                   )


viewFeedbackModal : Model -> Html Msg
viewFeedbackModal model =
    Bs.modal
        { id = "modal-comentarios"
        , isOpen = model.feedbackOpen
        , onClose = CloseFeedback
        , title = "Enviar comentarios"
        , centered = False
        , body =
            [ Html.p [ class "text-muted small" ]
                [ text "Contanos qué te gustaría que mejore, o qué encontraste roto." ]
            , textarea
                [ class "form-control"
                , Attr.rows 5
                , Attr.maxlength 2000
                , Attr.placeholder "Escribí acá..."
                , Attr.value model.feedbackText
                , onInput FeedbackChanged
                ]
                []
            , Html.p [ class "text-muted small mt-2 mb-0" ]
                [ text "Esto se manda a quienes desarrollan Repartix. No lleva tus datos ni tu sesión, así que no podemos responderte — si querés respuesta, dejanos cómo contactarte." ]
            ]
        , footer =
            [ Bs.btn Bs.Transparent [ Telemetry.click "feedback.cancel", onClick CloseFeedback ] [ text "Cancelar" ]
            , Bs.btn Bs.Primary
                [ Telemetry.click "feedback.send"
                , onClick SendFeedback
                , Attr.disabled (String.trim model.feedbackText == "")
                ]
                [ text "Enviar" ]
            ]
        }


viewChangelogModal : Model -> List Changelog.Entry -> Html Msg
viewChangelogModal model entries =
    Bs.modal
        { id = "modal-novedades"
        , isOpen = model.changelogOpen
        , onClose = CloseChangelog
        , title = "Novedades"
        , centered = False
        , body =
            if List.isEmpty entries then
                [ Html.p [ class "mb-0 text-center text-muted" ] [ text "No hay novedades nuevas." ] ]

            else
                [ Bs.listGroup [] (List.map viewChangelogEntry entries)
                , viewChangelogOpinion model.changelogOpinion
                ]
        , footer =
            Bs.btn Bs.Transparent [ Telemetry.click "changelog.close", onClick CloseChangelog ] [ text "Cerrar" ]
                :: (if List.isEmpty entries then
                        []

                    else
                        [ Bs.btn Bs.Primary [ Telemetry.click "changelog.mark_read", onClick MarkChangelogReadAndClose ] [ text "Marcar como leído" ] ]
                   )
        }


{-| Con tocar una opción ya se manda, como la encuesta de la repartija. La
respuesta queda mientras dure el layout, así no se vuelve a preguntar cada vez
que se abre el modal.
-}
viewChangelogOpinion : Maybe Opinion -> Html Msg
viewChangelogOpinion respuesta =
    case respuesta of
        Nothing ->
            div [ class "mt-3" ]
                [ Html.p [ class "mb-2 text-center" ] [ text "¿Con estos cambios la app está mejor o peor?" ]
                , div [ class "d-flex gap-2" ]
                    (List.map
                        (\opinion ->
                            Bs.btn Bs.Secondary
                                [ class "flex-grow-1 d-flex flex-column align-items-center gap-1"
                                , Telemetry.click "changelog.opinion"
                                , onClick (OpinarChangelog opinion)
                                ]
                                [ i [ class ("bi fs-4 " ++ Opinion.icono opinion) ] []
                                , span [] [ text (Opinion.label opinion) ]
                                ]
                        )
                        [ Mejor, Igual, Peor ]
                    )
                ]

        Just opinion ->
            Html.p [ class "mt-3 mb-0 text-center" ]
                [ i [ class ("bi text-success me-1 " ++ Opinion.icono opinion) ] []
                , text "¡Gracias! Respondiste "
                , Html.strong [] [ text (Opinion.label opinion) ]
                , text "."
                ]


viewChangelogEntry : Changelog.Entry -> Html Msg
viewChangelogEntry entry =
    Bs.listGroupItem []
        [ Html.strong [] [ text entry.title ]
        , Html.p [ class "mb-0 text-muted small mt-1" ] [ text entry.description ]
        ]
