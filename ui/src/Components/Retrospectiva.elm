module Components.Retrospectiva exposing (Config, cantidadDePantallas, view)

import Css
import Date
import Generated.Api exposing (Grupo, Lamina(..), Moneda, ParticipanteId, Premio(..))
import Html exposing (Html, button, div, h1, h2, i, img, p, span, text)
import Html.Attributes as Attr exposing (class, classList, type_)
import Html.Events exposing (onClick)
import Http
import Models.Grupo exposing (lookupNombreParticipante)
import Models.Moneda as Moneda
import RemoteData exposing (RemoteData(..), WebData)
import Utils.Day exposing (Day)
import Utils.Telemetry as Telemetry


type alias Config msg =
    { onCerrar : msg
    , onIrA : Int -> msg
    , onCompartir : msg
    , onVerResumen : msg
    }


type Pantalla
    = Portada
    | DelGrupo Lamina


pantallas : WebData (List Lamina) -> List Pantalla
pantallas laminas =
    case laminas of
        Success lista ->
            Portada :: List.map DelGrupo lista

        _ ->
            [ Portada ]


cantidadDePantallas : WebData (List Lamina) -> Int
cantidadDePantallas laminas =
    List.length (pantallas laminas)


view : Config msg -> Int -> Grupo -> WebData (List Lamina) -> Html msg
view config actual grupo laminas =
    let
        todas =
            pantallas laminas

        cantidad =
            List.length todas

        indice =
            clamp 0 (cantidad - 1) actual

        pantalla =
            todas
                |> List.drop indice
                |> List.head
                |> Maybe.withDefault Portada
    in
    div
        [ Css.retrospectiva
        , Attr.id "retrospectiva"
        , Attr.attribute "role" "dialog"
        , Attr.attribute "aria-modal" "true"
        , Attr.attribute "aria-label" "Retrospectiva del grupo"
        ]
        [ button
            [ type_ "button"
            , class "retrospectiva-cerrar"
            , Attr.attribute "aria-label" "Cerrar"
            , Telemetry.click "retrospectiva.cerrar"
            , onClick config.onCerrar
            ]
            [ i [ class "bi bi-x-lg" ] [] ]
        , button
            [ type_ "button"
            , class "retrospectiva-flecha"
            , Attr.attribute "aria-label" "Anterior"
            , Attr.disabled (indice == 0)
            , Telemetry.click "retrospectiva.anterior"
            , onClick (config.onIrA (indice - 1))
            ]
            [ i [ class "bi bi-chevron-left" ] [] ]
        , div [ Css.retrospectiva_historia ]
            (viewToques config indice cantidad
                ++ viewPantalla config grupo pantalla
                ++ [ viewPie config indice cantidad laminas pantalla ]
            )
        , button
            [ type_ "button"
            , class "retrospectiva-flecha"
            , Attr.attribute "aria-label" "Siguiente"
            , Attr.disabled (indice == cantidad - 1)
            , Telemetry.click "retrospectiva.siguiente"
            , onClick (config.onIrA (indice + 1))
            ]
            [ i [ class "bi bi-chevron-right" ] [] ]
        ]


viewToques : Config msg -> Int -> Int -> List (Html msg)
viewToques config indice cantidad =
    [ button
        [ type_ "button"
        , class "retrospectiva-toque anterior"
        , sinCapturar
        , Attr.attribute "aria-hidden" "true"
        , Attr.tabindex -1
        , onClick (config.onIrA (indice - 1))
        ]
        []
    , button
        [ type_ "button"
        , class "retrospectiva-toque siguiente"
        , sinCapturar
        , Attr.attribute "aria-hidden" "true"
        , Attr.tabindex -1
        , onClick
            (if indice == cantidad - 1 then
                config.onCerrar

             else
                config.onIrA (indice + 1)
            )
        ]
        []
    ]


viewPantalla : Config msg -> Grupo -> Pantalla -> List (Html msg)
viewPantalla config grupo pantalla =
    case pantalla of
        Portada ->
            [ div [ class "retrospectiva-contenido" ]
                [ viewAdorno
                , h1 [ class "retrospectiva-titulo" ]
                    [ span [ class "principal text-uppercase" ] [ text "Retrospectiva" ] ]
                , p [ class "retrospectiva-bajada" ] [ text "¡Descubrí datos curiosos de tu grupo de amigos!" ]
                , div [ class "retrospectiva-tarjeta" ]
                    [ div [ class "fs-2 text-truncate" ] [ text grupo.nombre ]
                    , div []
                        [ i [ class "bi bi-people me-2" ] []
                        , text (cantidadDe (List.length grupo.participantes) "Participante" "Participantes")
                        ]
                    ]
                , viewIlustracion 18
                ]
            ]

        DelGrupo lamina ->
            viewLamina config grupo lamina


viewLamina : Config msg -> Grupo -> Lamina -> List (Html msg)
viewLamina config grupo lamina =
    case lamina of
        LaminaDuracion { desde, hasta, dias } ->
            viewLaminaDeDato grupo
                12
                (if dias >= 365 then
                    { previa = "El grupo cumplió…", principal = "¡Su primer año!" }

                 else
                    { previa = "El grupo duró…", principal = "¡" ++ cantidadDe dias "día" "días" ++ "!" }
                )
                [ viewDato "bi-calendar-heart" (rangoDeFechas desde hasta) ]

        LaminaGastos { cantidad, diasDistintos } ->
            viewLaminaDeDato grupo
                13
                { previa = "Compartieron…", principal = "¡" ++ cantidadDe cantidad "gasto" "gastos" ++ "!" }
                [ viewDato "bi-cup-hot-fill" ("en " ++ cantidadDe diasDistintos "día distinto" "días distintos") ]

        LaminaMesMasMovido { mes, anio, cantidad } ->
            viewLaminaDeDato grupo
                14
                { previa = "El mes más movido fue…", principal = "¡" ++ capitalizar (nombreDeMes mes) ++ "!" }
                [ viewDato "bi-calendar3" (cantidadDe cantidad "gasto" "gastos" ++ " en " ++ nombreDeMes mes ++ " de " ++ String.fromInt anio) ]

        LaminaGranDia { dia, cantidad, porcentajeDelTotal } ->
            viewLaminaDeDato grupo
                16
                { previa = "El día más movido fue…", principal = "¡El " ++ String.fromInt (Date.day dia) ++ " de " ++ nombreDeMes (Date.monthNumber dia) ++ "!" }
                [ viewDato "bi-lightning-charge-fill" (cantidadDe cantidad "gasto" "gastos" ++ ", el " ++ String.fromInt porcentajeDelTotal ++ "% de todo lo gastado") ]

        LaminaParticipantes { cantidad, conCuenta } ->
            viewLaminaDeDato grupo
                11
                { previa = "En este grupo fueron…", principal = "¡" ++ cantidadDe cantidad "persona" "personas" ++ "!" }
                [ viewDato "bi-people-fill" (String.fromInt conCuenta ++ " con cuenta en Repartix") ]

        LaminaRachaDeMeses { meses } ->
            viewLaminaDeDato grupo
                12
                { previa = "Estuvieron juntos…", principal = "¡" ++ cantidadDe meses "mes" "meses" ++ " seguidos!" }
                [ viewDato "bi-fire" "con al menos un gasto cada mes" ]

        LaminaMonedas { monedas } ->
            viewLaminaDeDato grupo
                14
                { previa = "Gastaron en…", principal = "¡" ++ String.fromInt (List.length monedas) ++ " monedas!" }
                [ viewDato "bi-globe-americas" (listaDeMonedas monedas) ]

        LaminaRepartijas { tickets, items } ->
            viewLaminaDeDato grupo
                17
                { previa = "Repartieron…", principal = "¡" ++ cantidadDe items "ítem" "ítems" ++ "!" }
                [ viewDato "bi-receipt-cutoff" ("de " ++ cantidadDe tickets "ticket detallado" "tickets detallados") ]

        LaminaTransferenciasSaldadas { cantidad } ->
            viewLaminaDeDato grupo
                15
                { previa = "Saldaron…", principal = "¡" ++ cantidadDe cantidad "transferencia" "transferencias" ++ "!" }
                [ viewDato "bi-check2-circle" "cuentas claras, amistades largas" ]

        LaminaPremio { premio, ganadores } ->
            viewPremio grupo premio ganadores

        LaminaTodosIguales { participantes } ->
            viewLaminaDeDato grupo
                11
                { previa = "Este grupo…", principal = "¡Todos iguales!" }
                [ viewDato "bi-people-fill" ("Ninguno de los " ++ String.fromInt participantes ++ " se cortó solo") ]

        LaminaASaldar { pendientes } ->
            viewLaminaDeDato grupo
                15
                { previa = "Ahora solo falta…", principal = "¡Saldar!" }
                [ viewDato "bi-arrow-left-right" ("Quedan " ++ cantidadDe pendientes "transferencia" "transferencias")
                , button
                    [ type_ "button"
                    , class "btn btn-success mt-3 position-relative"
                    , sinCapturar
                    , Attr.style "z-index" "2"
                    , Telemetry.click "retrospectiva.ver_resumen"
                    , onClick config.onVerResumen
                    ]
                    [ text "Ver resumen" ]
                ]


viewPremio : Grupo -> Premio -> List ParticipanteId -> List (Html msg)
viewPremio grupo premio ganadores =
    let
        conGanadores ilustracion titulo icono dato =
            viewLaminaDeDato grupo
                ilustracion
                titulo
                [ div [ class "fs-2 text-truncate" ] [ text (nombres grupo ganadores) ]
                , viewDato icono dato
                ]
    in
    case premio of
        Mecenas { porcentaje } ->
            conGanadores 14 { previa = "El que más puso", principal = "El Mecenas" } "bi-cash-coin" ("adelantó el " ++ String.fromInt porcentaje ++ "% de lo gastado")

        Gloton { porcentaje } ->
            conGanadores 13 { previa = "El que más consumió", principal = "El Glotón" } "bi-egg-fried" ("consumió el " ++ String.fromInt porcentaje ++ "% de lo gastado")

        Rayo { minutos } ->
            conGanadores 10 { previa = "El que salda más rápido", principal = "El Rayo" } "bi-lightning-fill" (demoraAlSaldar minutos)

        Infaltable { gastos, total } ->
            conGanadores 16 { previa = "El que nunca faltó", principal = "El Infaltable" } "bi-star-fill" ("estuvo en " ++ String.fromInt gastos ++ " de " ++ cantidadDe total "gasto" "gastos")

        PagadorSerial { gastos } ->
            conGanadores 18 { previa = "El que más veces pagó", principal = "El Pagador Serial" } "bi-credit-card" ("pagó " ++ cantidadDe gastos "gasto" "gastos")

        GranGasto { gasto, porcentaje } ->
            conGanadores 14 { previa = "El que pagó lo más caro", principal = "El Gran Gasto" } "bi-gem" (gasto ++ ", el " ++ String.fromInt porcentaje ++ "% de lo gastado")

        Equilibrista { porcentaje } ->
            conGanadores 10
                { previa = "El que quedó más parejo", principal = "El Equilibrista" }
                "bi-symmetry-vertical"
                (if porcentaje == 0 then
                    "puso lo mismo que consumió"

                 else
                    "puso y consumió casi lo mismo, a " ++ String.fromInt porcentaje ++ "% de distancia"
                )

        Pedidor { items } ->
            conGanadores 13 { previa = "El que más pidió", principal = "El Pedidor" } "bi-basket" ("se adjudicó " ++ cantidadDe items "ítem" "ítems")

        Gourmet { item } ->
            conGanadores 17 { previa = "El paladar más fino", principal = "El Gourmet" } "bi-cup-straw" ("se pidió el ítem más caro: " ++ item)

        Abstemio { veces } ->
            conGanadores 16 { previa = "El que más pasó", principal = "El Abstemio" } "bi-slash-circle" ("dijo que no consumió " ++ cantidadDe veces "vez" "veces")

        Fundador { fecha } ->
            conGanadores 15 { previa = "El que empezó todo", principal = "El Fundador" } "bi-flag-fill" ("armó el grupo el " ++ String.fromInt (Date.day fecha) ++ " de " ++ nombreDeMes (Date.monthNumber fecha))

        BienAcompanado { porcentaje } ->
            conGanadores 13 { previa = "El que más compartió", principal = "El Bien Acompañado" } "bi-share-fill" ("el " ++ String.fromInt porcentaje ++ "% de lo que consumió lo compartió con otros")

        LoboSolitario { porcentaje } ->
            conGanadores 16 { previa = "El que menos compartió", principal = "El Lobo Solitario" } "bi-moon-stars" ("el " ++ String.fromInt porcentaje ++ "% de lo que consumió no lo compartió con nadie")

        DuplaInseparable { gastos } ->
            conGanadores 11 { previa = "Los que siempre van juntos", principal = "La Dupla Inseparable" } "bi-heart-fill" ("compartieron " ++ cantidadDe gastos "gasto" "gastos")

        VueltaTriunfal { diasDeSilencio } ->
            conGanadores 10 { previa = "El que volvió", principal = "La Vuelta Triunfal" } "bi-arrow-repeat" ("reapareció después de " ++ cantidadDe diasDeSilencio "día" "días" ++ " sin gastos")

        Administrador { cargas } ->
            conGanadores 15 { previa = "El que más cargó", principal = "El Administrador" } "bi-pencil-square" ("cargó o editó " ++ cantidadDe cargas "gasto" "gastos")

        Noctambulo { cargas } ->
            conGanadores 16 { previa = "El que carga de madrugada", principal = "El Noctámbulo" } "bi-moon-fill" ("cargó " ++ cantidadDe cargas "gasto" "gastos" ++ " entre las 0 y las 6")


viewLaminaDeDato : Grupo -> Int -> { previa : String, principal : String } -> List (Html msg) -> List (Html msg)
viewLaminaDeDato grupo ilustracion titulo tarjeta =
    [ viewEncabezado grupo
    , div [ class "retrospectiva-contenido" ]
        [ h2 [ class "retrospectiva-titulo" ]
            [ span [ class "previa" ] [ text titulo.previa ]
            , span [ class "principal" ] [ text titulo.principal ]
            ]
        , if List.isEmpty tarjeta then
            text ""

          else
            div [ class "retrospectiva-tarjeta" ] tarjeta
        , viewIlustracion ilustracion
        ]
    ]


viewEncabezado : Grupo -> Html msg
viewEncabezado grupo =
    div [ class "retrospectiva-encabezado" ]
        [ span [ class "marca" ] [ text "Retrospectiva" ]
        , span [ class "grupo" ] [ text grupo.nombre ]
        ]


viewDato : String -> String -> Html msg
viewDato icono dato =
    div [ class "dato" ]
        [ i [ class ("bi me-2 " ++ icono) ] []
        , text dato
        ]


viewIlustracion : Int -> Html msg
viewIlustracion numero =
    div [ class "retrospectiva-ilustracion", Attr.attribute "aria-hidden" "true" ]
        [ img [ Attr.src ("/retrospectiva/mascota-" ++ String.fromInt numero ++ ".webp"), Attr.alt "" ] [] ]


viewAdorno : Html msg
viewAdorno =
    img [ class "retrospectiva-adorno", Attr.src "/retrospectiva/icono.png", Attr.alt "", Attr.attribute "aria-hidden" "true" ] []


viewPie : Config msg -> Int -> Int -> WebData (List Lamina) -> Pantalla -> Html msg
viewPie config indice cantidad laminas pantalla =
    div [ class "retrospectiva-pie", sinCapturar ] <|
        case pantalla of
            Portada ->
                [ viewComenzar config laminas
                , viewCompartir config
                ]

            _ ->
                [ viewCompartir config
                , div [ class "retrospectiva-progreso", Attr.attribute "aria-hidden" "true" ]
                    (List.range 1 (cantidad - 1)
                        |> List.map (\n -> span [ classList [ ( "actual", n == indice ) ] ] [])
                    )
                ]


viewCompartir : Config msg -> Html msg
viewCompartir config =
    button
        [ type_ "button"
        , class "btn btn-link fs-5 text-decoration-none"
        , Telemetry.click "retrospectiva.compartir"
        , onClick config.onCompartir
        ]
        [ i [ class "bi bi-share me-2" ] []
        , text "Compartir esta lámina"
        ]


sinCapturar : Html.Attribute msg
sinCapturar =
    Attr.attribute "data-sin-capturar" ""


viewComenzar : Config msg -> WebData (List Lamina) -> Html msg
viewComenzar config laminas =
    case laminas of
        Success _ ->
            button
                [ type_ "button"
                , class "btn btn-success btn-lg px-4"
                , Telemetry.click "retrospectiva.comenzar"
                , onClick (config.onIrA 1)
                ]
                [ i [ class "bi bi-arrow-right me-2" ] []
                , text "Comenzar"
                ]

        Failure error ->
            p [ class "text-danger mb-0" ] [ text (mensajeDeError error) ]

        _ ->
            button [ type_ "button", class "btn btn-success btn-lg px-4", Attr.disabled True ]
                [ span [ class "spinner-border spinner-border-sm me-2", Attr.attribute "aria-hidden" "true" ] []
                , text "Preparando…"
                ]


mensajeDeError : Http.Error -> String
mensajeDeError error =
    case error of
        Http.BadStatus 404 ->
            "No encontramos este grupo."

        _ ->
            "No pudimos armar la retrospectiva. Probá de nuevo en un rato."


nombres : Grupo -> List ParticipanteId -> String
nombres grupo ganadores =
    case List.map (lookupNombreParticipante grupo) ganadores of
        [ uno ] ->
            uno

        [ uno, otro ] ->
            uno ++ " y " ++ otro

        varios ->
            String.join ", " varios


rangoDeFechas : Day -> Day -> String
rangoDeFechas desde hasta =
    let
        diaYMes fecha =
            String.fromInt (Date.day fecha) ++ " de " ++ nombreDeMes (Date.monthNumber fecha)
    in
    if desde == hasta then
        "El " ++ diaYMes desde

    else if Date.year desde == Date.year hasta && Date.monthNumber desde == Date.monthNumber hasta then
        "Del " ++ String.fromInt (Date.day desde) ++ " al " ++ diaYMes hasta

    else if Date.year desde == Date.year hasta then
        "Del " ++ diaYMes desde ++ " al " ++ diaYMes hasta

    else
        "Del " ++ diaYMes desde ++ " de " ++ String.fromInt (Date.year desde) ++ " al " ++ diaYMes hasta ++ " de " ++ String.fromInt (Date.year hasta)


nombreDeMes : Int -> String
nombreDeMes mes =
    [ "enero", "febrero", "marzo", "abril", "mayo", "junio", "julio", "agosto", "septiembre", "octubre", "noviembre", "diciembre" ]
        |> List.drop (mes - 1)
        |> List.head
        |> Maybe.withDefault ""


capitalizar : String -> String
capitalizar palabra =
    String.toUpper (String.left 1 palabra) ++ String.dropLeft 1 palabra


listaDeMonedas : List Moneda -> String
listaDeMonedas monedas =
    case List.reverse (List.map Moneda.toString monedas) of
        [] ->
            ""

        [ una ] ->
            una

        ultima :: resto ->
            String.join ", " (List.reverse resto) ++ " y " ++ ultima


demoraAlSaldar : Int -> String
demoraAlSaldar minutos =
    if minutos < 1 then
        "saldaba casi al instante"

    else if minutos < 60 then
        "saldaba en " ++ cantidadDe minutos "minuto" "minutos" ++ ", en promedio"

    else if minutos < 60 * 24 then
        "saldaba en " ++ cantidadDe (round (toFloat minutos / 60)) "hora" "horas" ++ ", en promedio"

    else if minutos < 60 * 24 * 14 then
        "saldaba en " ++ cantidadDe (round (toFloat minutos / (60 * 24))) "día" "días" ++ ", en promedio"

    else
        "saldaba en " ++ cantidadDe (round (toFloat minutos / (60 * 24 * 7))) "semana" "semanas" ++ ", en promedio"


cantidadDe : Int -> String -> String -> String
cantidadDe n singular plural =
    String.fromInt n
        ++ " "
        ++ (if n == 1 then
                singular

            else
                plural
           )
