module Components.BadgeDeNovedades exposing (view)

import Html exposing (Html, span, text)
import Html.Attributes as Attr exposing (class)


view : Int -> Int -> Html msg
view tope novedades =
    if novedades > 0 then
        span [ class "badge rounded-pill text-bg-primary ms-1", Attr.title "Cambios de otros desde la última vez que miraste" ]
            [ text
                (if novedades >= tope then
                    String.fromInt (tope - 1) ++ "+"

                 else
                    String.fromInt novedades
                )
            ]

    else
        text ""
